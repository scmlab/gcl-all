module Syntax.AbstractLN.Instances.Free () where

import Data.Either (lefts)
import Data.Set (Set)
import qualified Data.Set as Set
import GCL.Common (Free (..))
import GCL.Range (Range)
import Syntax.AbstractLN.Types
import Syntax.Common.Types (Name (..))

instance Free Var where
  freeVars = freeVarAt Nothing

freeVarAt :: Maybe Range -> Var -> Set Name
freeVarAt _ (BName _) = mempty
freeVarAt range (FName name) = Set.singleton (Name name range)

instance Free Type where
  freeVars (TLit _ _) = mempty
  freeVars (TVar var' range) = freeVarAt range var'
  freeVars (TApp f arg _) = freeVars f <> freeVars arg
  freeVars (TForall _ body _) = freeVars body
  freeVars TType = mempty

instance Free (Expr a) where
  freeVars (Lit _ _ _) = mempty
  freeVars (Var var' _ range) = freeVarAt range var'
  freeVars (Chain chain) = freeVars chain
  freeVars (App f arg _) = freeVars f <> freeVars arg
  -- Binder occurrences already use BName, so binder text is only a name hint.
  freeVars (Lam _ _ body _) = freeVars body
  freeVars (Quant op _ range term _) =
    freeVars op <> freeVars range <> freeVars term
  freeVars (Case scrutinee branches _) = freeVars scrutinee <> freeVars branches
  freeVars EHole {} = mempty

instance Free (Chain a) where
  freeVars (Pure expr _) = freeVars expr
  freeVars (More chain _ _ expr _) = freeVars chain <> freeVars expr

instance Free (Pattern a) where
  freeVars _ = mempty

instance Free (Stmt a) where
  freeVars (Skip _) = mempty
  freeVars (Abort _) = mempty
  freeVars (Assign assignments _) =
    foldMap freeVars (lefts (map fst assignments)) <> foldMap (freeVars . snd) assignments
  freeVars (AAssign array' index value _) =
    freeVars array' <> freeVars index <> freeVars value
  freeVars (Assert predicate _) = freeVars predicate
  freeVars (LoopInvariant invariant bound _) = freeVars invariant <> freeVars bound
  freeVars (Do commands _) = freeVars commands
  freeVars (If commands _) = freeVars commands
  freeVars (Spec _ _) = mempty
  freeVars (Alloc target args _) = freeVars target <> freeVars args
  freeVars (HLookup target address _) = freeVars target <> freeVars address
  freeVars (HMutate address value _) = freeVars address <> freeVars value
  freeVars (Dispose address _) = freeVars address

instance Free (GdCmd a) where
  freeVars (GdCmd guard body _) = freeVars guard <> freeVars body

instance Free (Program a) where
  freeVars program =
    (typeReferences `Set.difference` definedTypes)
      <> (termReferences `Set.difference` definedTerms)
    where
      definedTypes = Set.fromList (map fst (types program))
      definedTerms =
        Set.fromList (map fst (constrs program) ++ [name | (name, _, _) <- vals program])
      typeReferences =
        foldMap (freeVars . snd) (constrs program <> consts program <> vars program)
          <> foldMap (\(_, signature, _) -> freeVars signature) (vals program)
      termReferences =
        foldMap (\(_, _, body) -> freeVars body) (vals program)
          <> freeVars (props program)
          <> freeVars (prog program)
