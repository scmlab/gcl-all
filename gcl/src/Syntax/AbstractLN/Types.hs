{-# LANGUAGE DeriveGeneric #-}

module Syntax.AbstractLN.Types
  ( module Syntax.AbstractLN.Type,
    module Syntax.AbstractLN.Types,
  )
where

import Data.Text (Text)
import GCL.Range (Range)
import GHC.Generics (Generic)
import Syntax.AbstractLN.Type
import Syntax.Common (Name)
import Syntax.Common.BuiltInOp
import Prelude hiding (Ordering (..))

--------------------------------------------------------------------------------

-- | Program
data Program a
  = Program
  { types :: [(Name, Int)], -- user-defined types. e.g. List, Tree
    constrs :: [(Name, Type)], -- data constructors. e.g. cons :: a -> List a -> List a
    vals :: [(Name, Maybe Type, Maybe (Expr a))], -- functional values. e.g. f = \x -> x + 1
    consts :: [(Name, Type)], -- GCL constants. binders.
    vars :: [(Name, Type)], -- GCL variables. binders.
    props :: [Expr a], -- global properties
    prog :: [Stmt a], -- main program
    pragma :: [Pragma]
  }
  deriving (Eq, Show)

--------------------------------------------------------------------------------

data Stmt a
  = Skip (Maybe Range)
  | Abort (Maybe Range)
  | Assign [(Either Var Hole, Expr a)] (Maybe Range)
  | AAssign (Expr a) (Expr a) (Expr a) (Maybe Range)
  | Assert (Expr a) (Maybe Range)
  | LoopInvariant (Expr a) (Expr a) (Maybe Range)
  | Do [GdCmd a] (Maybe Range)
  | If [GdCmd a] (Maybe Range)
  | Spec Text Range
  | -- pointer operations
    Alloc Var [Expr a] (Maybe Range) --  p := new (e1,e2,..,en)
  | HLookup Var (Expr a) (Maybe Range) --  x := *e
  | HMutate (Expr a) (Expr a) (Maybe Range) --  *e1 := e2
  | Dispose (Expr a) (Maybe Range) --  dispose e
  --  | Block Program (Maybe Range)
  deriving (Eq, Show)

data GdCmd a = GdCmd (Expr a) [Stmt a] (Maybe Range)
  deriving (Eq, Show)

--------------------------------------------------------------------------------

-- NOTE: We include a annotation parameter `a` to put in type information
-- during type inference, it will be `()` before the process.
-- Types should be extracted with a `typeOf` (undefined for now) function
-- so the current design is mainly concerned with avoiding repetitve
-- calculations rather than uniformity.

-- TODO: implement `typeOf`

-- | Expressions
data Expr a
  = Lit Lit a (Maybe Range)
  | Var Var a (Maybe Range)
  | Chain (Chain a) a
  | App (Expr a) (Expr a) a (Maybe Range) -- avoid repeatedly calculating the result of apply two `Expr`s
  | Lam Text a (Expr a) (Maybe Range) -- type of the lambda variable
  | Quant (Expr a) [(Text, a)] (Expr a) (Expr a) (Maybe Range) -- type should be the term
  | Case (Expr a) [(Pattern, Expr a)] (Maybe Range) -- type should be each clause
  | EHole Hole a
  deriving (Eq, Show, Generic)

data Chain a = Pure (Expr a) (Maybe Range) | More (Chain a) Op (Expr a) (Maybe Range)
  deriving (Eq, Show, Generic)

var :: Var -> Expr ()
var v = Var v () Nothing

fname :: Text -> Expr ()
fname x = var (FName x)

bname :: Int -> Expr ()
bname i = var (BName i)

--------------------------------------------------------------------------------

-- | Pattern s
data Pattern
  = PattBinder Text (Maybe Range) -- binder
  | PattWildcard Range -- matches anything
  | PattConstructor (Either Lit Text) (Maybe Range) [Pattern] -- destructs a constructor
  deriving (Eq, Show, Generic)

-- | Literals
data Lit
  = Num Int
  | Bol Bool
  | Chr Char
  | Op Op
  deriving (Show, Eq, Generic)

----------------------------------------------------------------

-- | Hole
data Hole = Hole Text Int Range
  deriving (Eq, Show, Generic)

data Pragma
  = Proof Text Text
  deriving (Eq, Show)

----------------------------------------------------------------

-- | Classes
class LocallyNameless sntx where
  close :: [(Text, Int)] -> sntx -> sntx
  open :: [(Int, Text)] -> sntx -> sntx
