{-# LANGUAGE FlexibleInstances #-}

module GCL.DependencyLN where

import Control.Monad.Except (MonadError (throwError), runExcept)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State (evalStateT)
import Data.Graph (SCC, stronglyConnComp)
import Data.Map as Map (Map, elems, insertWith, traverseWithKey)
import Data.Set as Set (Set, delete, singleton, toList, union)
import qualified Data.Text.IO as Text
import GCL.Common (Free (freeVars))
import GCL.Type2.Types (TypeError (NotInScope))
import Syntax.AbstractLN hiding (Program)
import qualified Syntax.AbstractLN as LN
import Syntax.Common.Types (Name (Name), nameToText)
import qualified Syntax.Concrete.Instances.ToAbstractLN as Concrete
import qualified Syntax.Parser as Parser
import Control.Monad.Trans.Except (Except)
import Data.Foldable (Foldable(foldl'))

{-
  Dependency resolution returns topologically sorted SCCs of type definitions,
  constructors and functional values. Type definitions are guaranteed to appear
  before constructors and functional values.

  Dependency resolution assumes that identifiers are unique within their respective
  namespaces and that every constructor has an owning type, both guaranteed by
  `ToAbstractLN`.

  Dependency resolution is performed in the following steps.

  1. Traverse the AST and collect dependencies in two phases.

  1.1 Type phase
      Resolve dependencies between type definitions based on the signatures
      of their constructors.

  1.2 Term phase
      Resolve dependencies between constructors and functional values based
      on the free variables of their expressions.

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
  - Resolving dependencies between constructors and functional values.
  - Reporting unresolved references encountered during dependency resolution.
  - Grouping mutually recursive definitions into SCCs.
-}

data Definition
  = Type Name Int
  | Ctor Name Type
  | Val Name (Maybe Type) (Maybe Expr)
  deriving (Eq, Show)

data Program
  = Program
  {
    defs :: [SCC Definition],
    consts :: [(Name, Type)],
    vars :: [(Name, Type)],
    props :: [Expr],
    prog :: [Stmt],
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

type UnresolvedDepNode = DepNode (Maybe Definition) Set

type UnresolvedDepMap = DepMap UnresolvedDepNode

type ResolvedDepNode = DepNode Definition []

type ResolvedDepMap = DepMap ResolvedDepNode

type DepMonad = Except TypeError

evalDependencyResolution :: LN.Program -> Either TypeError Program
evalDependencyResolution = runExcept . resolveDependency

resolveDependency :: LN.Program -> DepMonad Program
resolveDependency prog' = do
  let unresolvedDeps = resolveProgram prog'
  resolvedDeps <- mapM validateDependency unresolvedDeps
  let sccs = concatMap toTopSortedSCC resolvedDeps
  return $ Program sccs (LN.consts prog') (LN.vars prog') (LN.props prog') (LN.prog prog') (LN.pragma prog')
  where
    toTopSortedSCC :: ResolvedDepMap -> [SCC Definition]
    toTopSortedSCC = reverse . stronglyConnComp . Map.elems

resolveProgram :: LN.Program -> [UnresolvedDepMap]
resolveProgram prog' = [typeDeps, termDeps]
  where
    typeDeps = foldl' resolveTypeDef mempty (types' <> constrs')
    termDeps = foldl' resolveTermDef mempty (constrs' <> vals')

    types' = map mapType (LN.types prog')
    constrs' = map mapCtor (LN.constrs prog')
    vals' = map mapVal (LN.vals prog')

-- Type definitions must be registered first, which has to be in front of constructors.
resolveTypeDef :: UnresolvedDepMap -> Definition -> UnresolvedDepMap
resolveTypeDef deps def@Type {} = registerDependency def deps
resolveTypeDef deps (Ctor name typ) = do
  let ownerTyp = typeHead $ resultType typ
      freeTyps = freeVars typ

  -- ChAoS(Dep): Is this guaranteed to always have owner type?
  case ownerTyp of
    Just ownerTyp' -> do
      let dependencies = Set.delete ownerTyp' freeTyps
      foldl' (flip (`addDependency` ownerTyp')) deps dependencies
    Nothing -> error ("constructor " <> show (nameToText name) <> " doesn't have any owner type")
resolveTypeDef deps _ = deps

-- Constructor definitions must be registered first, which has to be in front of constructors.
resolveTermDef :: UnresolvedDepMap -> Definition -> UnresolvedDepMap
resolveTermDef deps def@Ctor {} =
  registerDependency def deps
resolveTermDef deps def@(Val name _ expr) =
  foldl' (flip (`addDependency` name)) (registerDependency def deps) (freeVars expr)
resolveTermDef deps _ = deps

-- | Registers a dependency graph node to the map. This function does not recognize
-- definition's namespace.
registerDependency :: Definition -> UnresolvedDepMap -> UnresolvedDepMap
registerDependency def = Map.insertWith fillSlot name (Just def, name, mempty)
  where
    name :: Name
    name = defName def

    fillSlot (newDef, _, _) (_, depName, ds) = (newDef, depName, ds)

addDependency :: Name -> Name -> UnresolvedDepMap -> UnresolvedDepMap
addDependency dependant dependency =
  insertWith
    ( \(_, _, newDeps) (def, depName, oldDeps) ->
        (def, depName, Set.union newDeps oldDeps)
    )
    dependant
    (Nothing, dependant, Set.singleton dependency)

validateDependency :: UnresolvedDepMap -> DepMonad ResolvedDepMap
validateDependency = traverseWithKey validateEntry
  where
    validateEntry :: Name -> UnresolvedDepNode -> DepMonad ResolvedDepNode
    validateEntry name (Nothing, _, _) = throwError $ NotInScope name
    validateEntry _ (Just def, name, deps') = return (def, name, Set.toList deps')

-- Utilities

mapType :: (Name, Int) -> Definition
mapType (name, arity) = Type name arity

mapCtor :: (Name, Type) -> Definition
mapCtor (name, typ) = Ctor name typ

mapVal :: (Name, Maybe Type, Maybe Expr) -> Definition
mapVal (name, typ, expr) = Val name typ expr

defName :: Definition -> Name
defName (Type name _) = name
defName (Ctor name _) = name
defName (Val name _ _) = name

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
      let conversion = runReaderT (Concrete.toAbstract concrete) ([], [], [], False, [])
      case runExcept (evalStateT conversion 0) of
        Left err -> print err
        Right abstract -> either print print (evalDependencyResolution abstract)
