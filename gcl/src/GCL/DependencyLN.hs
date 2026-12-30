module GCL.DependencyLN where

import Control.Monad.Except (MonadError (throwError), runExcept)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State (evalStateT)
import Control.Monad.Trans.Except (Except)
import Data.Bitraversable (bimapM)
import Data.Foldable (Foldable (foldl'))
import Data.Graph (SCC, stronglyConnComp)
import Data.Map as Map (Map, elems, insertWith, traverseWithKey)
import Data.Set as Set (Set, delete, difference, fromList, singleton, toList, union)
import qualified Data.Text.IO as Text
import GCL.Common (Free (freeVars))
import GCL.Type2.Types (TypeError (NotInScope))
import Syntax.AbstractLN hiding (Program)
import qualified Syntax.AbstractLN as LN
import Syntax.Common.Types (Name (Name), nameToText)
import Syntax.Concrete.Instances.ToAbstractLN (emptyScopeEnv)
import qualified Syntax.Concrete.Instances.ToAbstractLN as Concrete
import qualified Syntax.Parser as Parser

{-
  Dependency resolution returns topologically sorted SCCs of type definitions,
  constructors and functional values.

  Dependency resolution assumes that identifiers are unique within their respective
  namespaces and that every constructor has an owning type, both guaranteed by
  `ToAbstractLN`.

  Dependency resolution is performed in the following steps.

  1. Traverse the AST and collect dependencies in two phases.

  1.1 Type phase
      Resolve dependencies between type definitions based on the signatures
      of their constructors.

  1.2 Term phase
      Resolve dependencies between functional values based on the free
      variables of their expressions, excluding references to constructors.

      Both phases allow forward references, whose existence is validated
      after all definitions have been collected.

  2. Validate the collected dependencies and report a `NotInScope` error
     if any referenced definition does not exist.

  3. Construct and topologically sort the SCCs of each phase independently,
     grouping mutually recursive definitions together.

     Combine the results of both phases into an intermediate `Program`
     for subsequent type checking.

  This pass is responsible for:
  - Resolving dependencies between type definitions.
  - Resolving dependencies between functional values.
  - Reporting unresolved references encountered during dependency resolution.
  - Grouping mutually recursive definitions into SCCs.
-}

data Program = Program
  { types :: [SCC (Name, Int)],
    constrs :: [(Name, Type)],
    vals :: [SCC (Name, Maybe Type, Maybe (Expr ()))],
    consts :: [(Name, Type)],
    vars :: [(Name, Type)],
    props :: [Expr ()],
    prog :: [Stmt ()],
    pragma :: [Pragma]
  }
  deriving (Eq, Show)

-- | A dependency graph node consists of a definition, its name and
-- a collection of names that depend on it.
--
-- For example, if A depends on B, the node of B contains A in its
-- collection of dependants.
--
-- The tuple structure is required by `Data.Graph.stronglyConnComp`.
type DepNode val t = (val, Name, t Name)

type DepMap node = Map Name node

type UnresolvedDepNode a = DepNode (Maybe a) Set

type UnresolvedDepMap a = DepMap (UnresolvedDepNode a)

type ResolvedDepNode a = DepNode a []

type ResolvedDepMap a = DepMap (ResolvedDepNode a)

type DepM = Except TypeError

evalDependencyResolution :: LN.Program () -> Either TypeError Program
evalDependencyResolution = runExcept . resolveDependency

resolveDependency :: LN.Program () -> DepM Program
resolveDependency prog' = do
  let unresolvedDeps = resolveProgram prog'
  (typeSccs, valSccs) <- bimapM validateAndToSCC validateAndToSCC unresolvedDeps
  return $
    Program
      typeSccs
      (LN.constrs prog')
      valSccs
      (LN.consts prog')
      (LN.vars prog')
      (LN.props prog')
      (LN.prog prog')
      (LN.pragma prog')
  where
    validateAndToSCC :: UnresolvedDepMap a -> DepM [SCC a]
    validateAndToSCC = fmap toSCC . validateDependency

    toSCC :: ResolvedDepMap a -> [SCC a]
    toSCC = reverse . stronglyConnComp . Map.elems

resolveProgram :: LN.Program () -> (UnresolvedDepMap (Name, Int), UnresolvedDepMap (Name, Maybe Type, Maybe (Expr ())))
resolveProgram prog' = (typeDeps, termDeps)
  where
    typeDeps = foldl' resolveTypeDef mempty (types' <> constrs')
    termDeps = foldl' (resolveValDef ctorNames) mempty (LN.vals prog')

    types' = map Left (LN.types prog')
    constrs' = map Right (LN.constrs prog')
    ctorNames = Set.fromList (map fst (LN.constrs prog'))

resolveTypeDef :: UnresolvedDepMap (Name, Int) -> Either (Name, Int) (Name, Type) -> UnresolvedDepMap (Name, Int)
resolveTypeDef deps (Left def@(name, _)) = registerDependency name def deps
resolveTypeDef deps (Right (name, typ))
  | Just ownerTyp' <- typeHead $ resultType typ =
      let freeTyps = freeVars typ
          dependencies = Set.delete ownerTyp' freeTyps
       in foldl' (flip (`addDependency` ownerTyp')) deps dependencies
  | otherwise = error ("Constructor '" <> show (nameToText name) <> "' doesn't have any owner type")

resolveValDef ::
  Set Name ->
  UnresolvedDepMap (Name, Maybe Type, Maybe (Expr ())) ->
  (Name, Maybe Type, Maybe (Expr ())) ->
  UnresolvedDepMap (Name, Maybe Type, Maybe (Expr ()))
resolveValDef ctorNames deps def@(name, _, expr) =
  foldl' (flip (`addDependency` name)) (registerDependency name def deps) valDeps
  where
    -- Discards constructors from free variables as they are not participated in
    -- functional value's dependency resolution.
    valDeps = freeVars expr `Set.difference` ctorNames

registerDependency :: Name -> a -> UnresolvedDepMap a -> UnresolvedDepMap a
registerDependency name def = Map.insertWith fillSlot name (Just def, name, mempty)
  where
    fillSlot (newDef, _, _) (_, depName, ds) = (newDef, depName, ds)

addDependency :: Name -> Name -> UnresolvedDepMap a -> UnresolvedDepMap a
addDependency dependant dependency = Map.insertWith addEdge dependant (Nothing, dependant, Set.singleton dependency)
  where
    addEdge (_, _, newDeps) (def, depName, oldDeps) = (def, depName, Set.union newDeps oldDeps)

validateDependency :: UnresolvedDepMap a -> DepM (ResolvedDepMap a)
validateDependency = traverseWithKey validateEntry
  where
    validateEntry :: Name -> UnresolvedDepNode a -> DepM (ResolvedDepNode a)
    validateEntry name (Nothing, _, _) = throwError $ NotInScope name
    validateEntry _ (Just def, name, deps') = return (def, name, Set.toList deps')

-- Types

-- | Gets the final result type
resultType :: Type -> Type
resultType (TForall _ t _) = resultType t
resultType (TApp (TApp (TLit TArrow _) _ _) r _) = resultType r
resultType t = t

-- | Gets owner type's name if there's any.
typeHead :: Type -> Maybe Name
typeHead (TApp f _ _) = typeHead f
typeHead (TVar (FName n) r) = Just (Name n r)
typeHead _ = Nothing

-- | Print a GCL file's resolved program, including its dependency groups.
testDep :: FilePath -> IO ()
testDep path = do
  source <- Text.readFile path
  case Parser.scanAndParse Parser.program path source of
    Left err -> print err
    Right concrete -> do
      let conversion = runReaderT (Concrete.toAbstract concrete) emptyScopeEnv
      case runExcept (evalStateT conversion 0) of
        Left err -> print err
        Right abstract -> either print print (evalDependencyResolution abstract)
