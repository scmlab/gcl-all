{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module GCL.SMT.Proof (evaluateAsString) where

import Control.Exception (ErrorCall, Handler (..), IOException, catches, displayException)
import Control.Monad (forM)
import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT)
import Control.Monad.Trans.State.Lazy (evalStateT, get, modify, put)
import Data.Either (isLeft)
import qualified Data.IntSet as IntSet
import qualified Data.Map as Map
import Data.Maybe (isJust, isNothing)
import Data.SBV
  ( Kind (KBool, KChar, KUnbounded),
    SBVException (sbvExceptionReceived),
    SBool,
    SMTReasonUnknown (UnknownTimeOut),
    SMTResult (Unknown, Unsatisfiable),
    ThmResult (..),
  )
import Data.SBV.Control (SMTOption (OptionKeyword))
import Data.SBV.Dynamic
  ( Quantifier (..),
    SVal,
    svAnd,
    svAsInteger,
    svDivide,
    svEqual,
    svExp,
    svGreaterEq,
    svGreaterThan,
    svInteger,
    svIte,
    svLessEq,
    svLessThan,
    svMinus,
    svMkSymVar,
    svNot,
    svNotEqual,
    svOr,
    svPlus,
    svRem,
    svTimes,
    svUNeg,
    svUninterpreted,
  )
import Data.SBV.Internals (SBV (..), UICodeKind (UINone), VarContext (NonQueryVar))
import qualified Data.SBV.Trans as Trans
import qualified Data.Text as Text
import GCL.SMT.Types
  ( BuildState,
    Convert (convert),
    ProofBuilder (..),
    SValue (..),
  )
import qualified Syntax.Abstract.Types as A
import qualified Syntax.Common.Types as C
import qualified Syntax.Typed.Operator as Op
import Syntax.Typed.Structure (pathChildren)
import qualified Syntax.Typed.Types as T

runProof :: Integer -> T.Expr -> IO (Either String ThmResult)
runProof timeoutMs expr =
  catches
    ( runExceptT $ Trans.prove $ do
        Trans.setTimeOut timeoutMs
        -- Otherwise SBV waits five seconds for more output after an error.
        Trans.setOption (OptionKeyword ":error-behavior" ["immediate-exit"])
        result <- evalStateT (buildProof expr) mempty
        case result of
          SVal v -> return $ toBool v
          SFunc _ -> lift $ throwError "Expected a predicate value, not a function"
    )
    [ Handler (\e -> return $ Left $ show (e :: ErrorCall)),
      -- For example, z3 rejects a function that has the name of an SBV variable.
      Handler (\e -> return $ Left $ "The SMT solver reported an error." <> foldMap ("\n\n" <>) (sbvExceptionReceived e)),
      -- SBV can raise a broken pipe error while closing the solver's stdin.
      Handler (\e -> return $ Left $ "An I/O error occurred while running the SMT solver.\n\n" <> displayException (e :: IOException))
    ]
  where
    toBool :: SVal -> SBool
    toBool = SBV

-- | Pass the 'reduceAll' results for the global properties and the proof
--   obligation. A 'Left' means that the reduction limit was reached with a
--   redex remaining.
--   A non-positive millisecond budget skips the solver entirely.
evaluateAsString :: Integer -> [Either T.Expr T.Expr] -> Either T.Expr T.Expr -> IO String -- XXX: merging `Either` to a `String` is probably a bad idea
evaluateAsString timeoutMs reducedGlobalProps reducedPred
  | timeoutMs <= 0 = return "Timeout"
  | otherwise = do
      let globalProps = map (either id id) reducedGlobalProps
          (expr', stripped) = stripImplies (Op.implies (Op.conjunct globalProps) (either id id reducedPred))
      result <- runProof timeoutMs expr'
      return $ case result of
        Left err -> "Unknown.\n\n" <> err
        Right (ThmResult (Unknown _ UnknownTimeOut)) -> "Timeout"
        Right proofResult@(ThmResult (Unsatisfiable {})) -> show proofResult
        Right proofResult
          -- A counterexample may rely on an assumption that was stripped.
          | stripped ->
              "Unknown.\n\nSome hypotheses were omitted\
              \, and the result does not establish whether the original proof obligation holds."
          -- A counterexample can assign arbitrary values to definitions
          -- that remain in the hypotheses or the goal.
          | isLeft reducedPred || any isLeft reducedGlobalProps ->
              "Unknown.\n\nSome definitions were not fully unfolded\
              \, and the result does not establish whether the original proof obligation holds."
          | otherwise -> show proofResult

-- Replace assumption conjuncts containing unsupported expressions with True.
stripImplies :: T.Expr -> (T.Expr, Bool)
stripImplies (T.App (T.App op lhs lr) rhs rr)
  | isImplication op =
      let (lhs', stripped) = stripConjuncts lhs
          (rhs', stripped') = stripImplies rhs
       in (T.App (T.App op lhs' lr) rhs' rr, stripped || stripped')
stripImplies expr = (expr, False)

stripConjuncts :: T.Expr -> (T.Expr, Bool)
stripConjuncts (T.App (T.App op lhs lr) rhs rr)
  | isConjunction op =
      let (lhs', stripped) = stripConjuncts lhs
          (rhs', stripped') = stripConjuncts rhs
       in (T.App (T.App op lhs' lr) rhs' rr, stripped || stripped')
stripConjuncts expr = stripExpr expr

stripExpr :: T.Expr -> (T.Expr, Bool)
stripExpr expr
  | hasStripTarget expr = (Op.true, True)
stripExpr expr = (expr, False)

hasStripTarget :: T.Expr -> Bool
hasStripTarget (T.Case scrutinee clauses _) = case checkClauses clauses of
  Left _ -> True
  Right (CaseBranches guarded _ fallback) ->
    hasStripTarget scrutinee || any (hasStripTarget . snd) guarded || hasStripTarget fallback
hasStripTarget T.Subst {} = True
hasStripTarget expr =
  unsupportedQuantifier expr || isApplication expr || unsupportedPower expr || visitChildren expr
  where
    -- pathChildren lists chain operands right to left. Preserve the existing
    -- left-to-right order for short-circuiting.
    visitChildren (T.Chain chain) = visitChain chain
    visitChildren other = any hasStripTarget (pathChildren other)
    visitChain (T.Pure operand) = hasStripTarget operand
    visitChain (T.More chain _ _ operand) = visitChain chain || hasStripTarget operand

    unsupportedQuantifier (T.Quant op _ _ _ _) = isNothing (quantifierKind op)
    unsupportedQuantifier _ = False

    isApplication (T.App (T.Var {}) _ _) = True
    isApplication (T.App (T.Const {}) _ _) = True
    isApplication _ = False

    unsupportedPower (T.App (T.App (T.Op (C.ArithOp (C.Exp _)) _) _ _) exponentExpr _) =
      -- Checked first: it is cheap, and constantInt could compute large
      -- powers before it reaches a variable.
      hasSymbolic exponentExpr
        || case constantInt exponentExpr of
          Nothing -> True
          Just n -> isJust (exponentError n)
    unsupportedPower _ = False

    hasSymbolic T.Var {} = True
    hasSymbolic T.Const {} = True
    hasSymbolic other = any hasSymbolic (pathChildren other)

-- | Evaluate integer literals, numeric negation, and the binary operators in
--   'intOp', which the SMT translation also uses. Return 'Nothing' when the
--   expression cannot be evaluated within this subset.
constantInt :: T.Expr -> Maybe Integer
constantInt = (>>= svAsInteger) . value
  where
    value (T.Lit (A.Num n) _ _) = Just $ svInteger KUnbounded (toInteger n)
    value (T.App (T.Op (C.ArithOp (C.NegNum _)) _) operand _) = svUNeg <$> value operand
    value (T.App (T.App (T.Op (C.ArithOp op) _) l _) r _) = do
      apply <- intOp op
      l' <- value l
      r' <- value r
      either (const Nothing) Just (apply l' r')
    value _ = Nothing

isImplication, isConjunction :: T.Expr -> Bool
isImplication (T.Op (C.ArithOp (C.Implies _)) _) = True
isImplication (T.Op (C.ArithOp (C.ImpliesU _)) _) = True
isImplication _ = False
isConjunction (T.Op (C.ArithOp (C.Conj _)) _) = True
isConjunction (T.Op (C.ArithOp (C.ConjU _)) _) = True
isConjunction _ = False

instance ProofBuilder T.Expr where
  buildProof (T.Lit lit _ _) = return $ convert lit
  buildProof (T.Var name ty _) = lookupVariable name ty
  buildProof (T.Const name ty _) = lookupVariable name ty
  buildProof (T.Op op _) = do
    return $ SFunc $ opToFunc op
  buildProof (T.Chain chain) = buildProof chain
  buildProof (T.App l r _) = do
    l' <- buildProof l
    r' <- buildProof r
    case l' of
      SFunc func -> func r'
      _ -> throwError "Unable to apply on literal values"
  buildProof (T.Quant opExpr bounds condExpr expr _) = do
    quant <- case quantifierKind opExpr of
      Just supported -> return supported
      Nothing -> throwError "Unsupported quantifier."
    bindings <- forM bounds $ \(name, ty) -> case ty of
      A.TBase base _ -> do
        value <- mkFreshSymVar quant base name
        pure (name, value)
      _
        -- Uninterpreted functions with the same name are the same function.
        | isJust (arrowResultType ty) -> throwError "The SMT solver cannot handle quantifiers over functions."
        | otherwise -> throwError "Unsupported type lookup"
    (condExpr', expr') <-
      withBinders bindings $
        (,) <$> buildProof condExpr <*> buildProof expr
    case (condExpr', expr') of
      (SVal condVal, SVal exprVal) -> return $ convert $ case quant of
        ALL -> svNot condVal `svOr` exprVal
        EX -> condVal `svAnd` exprVal
      _ -> throwError $ "Not a valid quantifier expression"
  buildProof (T.Case scrutinee clauses _) = do
    CaseBranches guarded binder fallback <- either throwError pure (checkClauses clauses)
    value <- buildProof scrutinee
    branches <- forM guarded $ \(lit, body) -> do
      condition <- lift2' svEqual value (convert lit) >>= asVal
      body' <- buildProof body >>= asVal
      pure (condition, body')
    let buildFallback = buildProof fallback >>= asVal
    fallback' <- case binder of
      Just name -> withBinders [(name, value)] buildFallback
      Nothing -> buildFallback
    pure $ SVal $ foldr (uncurry svIte) fallback' branches
  buildProof (T.Subst _ _) =
    throwError "The SMT solver cannot handle a pending substitution. After an assignment, a hole or a recursive definition can leave one."
  buildProof expr = throwError $ "Unsupported expression: " ++ show expr

-- | Literal branches in source order, followed by an exhaustive fallback
--   with an optional binder for the scrutinee.
data CaseBranches = CaseBranches [(A.Lit, T.Expr)] (Maybe C.Name) T.Expr

-- | Keep the first occurrence of each pattern and stop at the first clause
--   that completes coverage.
checkClauses :: [T.CaseClause] -> Either String CaseBranches
checkClauses = go IntSet.empty Nothing []
  where
    go _ _ _ [] = Left "The SMT solver cannot handle a case expression that does not cover every value."
    go seenInts seenBool guarded (T.CaseClause pattern' body : rest) = case pattern' of
      A.PattLit lit@(A.Num n)
        | IntSet.member n seenInts -> go seenInts seenBool guarded rest
        | otherwise -> go (IntSet.insert n seenInts) seenBool ((lit, body) : guarded) rest
      A.PattLit lit@(A.Bol b) -> case seenBool of
        Nothing -> go seenInts (Just b) ((lit, body) : guarded) rest
        Just seen
          | seen == b -> go seenInts seenBool guarded rest
          | otherwise -> fallback Nothing
      A.PattBinder name -> fallback (Just name)
      A.PattWildcard _ -> fallback Nothing
      _ -> Left "The SMT solver cannot handle this kind of pattern."
      where
        fallback binder = Right (CaseBranches (reverse guarded) binder body)

-- | Run an action in the scope of these binders, which hide outer variables of
--   the same name. Free variables that the action meets first are kept, so that
--   later occurrences refer to the same ones.
withBinders :: [(C.Name, SValue)] -> BuildState a -> BuildState a
withBinders bindings action = do
  outer <- get
  put (Map.fromList bindings `Map.union` outer)
  result <- action
  let restore (name, _) = Map.alter (const (Map.lookup name outer)) name
  modify (\inner -> foldr restore inner bindings)
  return result

-- | The variable of this name, created on first use.
lookupVariable :: C.Name -> A.Type -> BuildState SValue
lookupVariable name ty = do
  vars <- get
  case Map.lookup name vars of
    Just var -> pure var
    Nothing -> case ty of
      A.TBase base _ -> do
        lit <- mkFreshSymVar ALL base name
        put (Map.insert name lit vars)
        pure lit
      _
        | isJust (arrowResultType ty) -> mkUninterpretedFunc (Text.unpack (C.nameToText name)) ty
        | otherwise -> throwError "Unsupported type lookup"

arrowResultType :: A.Type -> Maybe A.Type
arrowResultType (A.TApp (A.TApp (A.TOp (C.Arrow _)) _ _) retTy _) = Just retTy
arrowResultType _ = Nothing

mkUninterpretedFunc :: String -> A.Type -> BuildState SValue
mkUninterpretedFunc name = build []
  where
    build :: [SVal] -> A.Type -> BuildState SValue
    build collected (A.TBase base _) =
      return $ SVal $ svUninterpreted (baseTyToKind base) name (UINone True) (reverse collected)
    build collected ty
      | Just retTy <- arrowResultType ty =
          return $ SFunc $ \arg -> do
            arg' <- asVal arg
            build (arg' : collected) retTy
      | otherwise = throwError $ "Unsupported uninterpreted function type layer: " ++ show ty

instance ProofBuilder T.Chain where
  buildProof chain = do
    (lastOperand, comparisons) <- buildChain chain
    return $ maybe lastOperand SVal comparisons

-- Keep the last operand separate from the comparisons already made. The next
-- comparison uses that operand, rather than the Boolean result of the chain.
buildChain :: T.Chain -> BuildState (SValue, Maybe SVal)
buildChain (T.Pure expr) = do
  operand <- buildProof expr
  return (operand, Nothing)
buildChain (T.More chain op _ expr) = do
  (prevOperand, cmp) <- buildChain chain
  operand <- buildProof expr
  comparisonFunction <- opToFunc op prevOperand
  comparison <- case comparisonFunction of
    SFunc f -> f operand >>= asVal
    _ -> throwError "Unable to apply comparison operator"
  let allComparisons = maybe comparison (`svAnd` comparison) cmp
  return (operand, Just allComparisons)

opToFunc :: C.Op -> (SValue -> BuildState SValue)
opToFunc (C.ChainOp op) = case op of
  C.EQ _ -> genBinaryFunc svEqual
  C.NEQ _ -> genBinaryFunc svNotEqual
  C.NEQU _ -> genBinaryFunc svNotEqual
  C.LTE _ -> genBinaryFunc svLessEq
  C.LTEU _ -> genBinaryFunc svLessEq
  C.GTE _ -> genBinaryFunc svGreaterEq
  C.GTEU _ -> genBinaryFunc svGreaterEq
  C.LT _ -> genBinaryFunc svLessThan
  C.GT _ -> genBinaryFunc svGreaterThan
  _ -> return $ throwError $ "Unsupported chain op: " <> show op
opToFunc (C.ArithOp op)
  | Just apply <- intOp op =
      curry'
        ( \x y -> do
            x' <- asVal x
            y' <- asVal y
            either throwError (return . convert) (apply x' y')
        )
opToFunc (C.ArithOp op) = case op of
  -- FIXME(ChAoS): Somehow svImplies is not visible?
  C.Implies _ -> genBinaryFunc (\x y -> svNot x `svOr` y)
  C.ImpliesU _ -> genBinaryFunc (\x y -> svNot x `svOr` y)
  C.Conj _ -> genBinaryFunc svAnd
  C.ConjU _ -> genBinaryFunc svAnd
  C.Disj _ -> genBinaryFunc svOr
  C.DisjU _ -> genBinaryFunc svOr
  C.Neg _ -> genUnaryFunc svNot
  C.NegU _ -> genUnaryFunc svNot
  C.NegNum _ -> genUnaryFunc svUNeg
  _ -> return $ throwError $ "Unsupported arith op: " <> show op
opToFunc (C.TypeOp _) = return $ throwError "Type Op is not yet implemented"

-- | The binary integer operators. The result is an error message if the
--   operands are not supported.
intOp :: C.ArithOp -> Maybe (SVal -> SVal -> Either String SVal)
intOp op = case op of
  C.Add _ -> total svPlus
  C.Sub _ -> total svMinus
  C.Mul _ -> total svTimes
  C.Div _ -> total svDivide
  C.Mod _ -> total svRem
  C.Max _ -> total (\x y -> svIte (x `svGreaterThan` y) x y)
  C.Min _ -> total (\x y -> svIte (x `svLessThan` y) x y)
  C.Exp _ -> Just power
  _ -> Nothing
  where
    total f = Just (\x y -> Right (f x y))

    power x y = case svAsInteger y of
      Nothing -> Left "The SMT solver cannot handle symbolic exponents."
      Just n -> maybe (Right (svExp x y)) Left (exponentError n)

-- | Why a concrete exponent is not supported, or 'Nothing' if it is.
exponentError :: Integer -> Maybe String
exponentError n
  | n < 0 = Just "The SMT solver cannot handle negative exponents."
  | n > maxExponent = Just $ "The SMT solver cannot handle exponents larger than " <> show maxExponent <> "."
  | otherwise = Nothing

-- | 'svExp' expands a power into multiplications before z3 starts, so the
--   solver timeout does not cover that work. z3 can also overrun its timeout
--   on large powers: @x^1000 >= 0@ takes well under a second, but
--   @x^10000 >= 0@ takes several.
maxExponent :: Integer
maxExponent = 1000

genUnaryFunc :: (SVal -> SVal) -> (SValue -> BuildState SValue)
genUnaryFunc = lift1'

genBinaryFunc :: (SVal -> SVal -> SVal) -> (SValue -> BuildState SValue)
genBinaryFunc = curry' . lift2'

lift1' :: (SVal -> SVal) -> SValue -> BuildState SValue
lift1' f x = do
  x' <- asVal x
  return $ convert $ f x'

lift2' :: (SVal -> SVal -> SVal) -> SValue -> SValue -> BuildState SValue
lift2' f x y = do
  x' <- asVal x
  y' <- asVal y
  return $ convert $ f x' y'

curry' :: (SValue -> SValue -> BuildState SValue) -> (SValue -> BuildState SValue)
curry' f x = return $ SFunc $ \y -> f x y

mkFreshSymVar :: Quantifier -> A.TBase -> C.Name -> BuildState SValue
mkFreshSymVar quant baseTy name = do
  env <- Trans.symbolicEnv
  let context = NonQueryVar (Just quant)
      label = Text.unpack (C.nameToText name)
  SVal <$> liftIO (svMkSymVar context (baseTyToKind baseTy) (Just label) env)

asVal :: SValue -> BuildState SVal
asVal (SVal v) = return v
asVal _ = throwError "Not a sval"

baseTyToKind :: A.TBase -> Kind
baseTyToKind baseTy = case baseTy of
  A.TInt -> KUnbounded
  A.TBool -> KBool
  A.TChar -> KChar

quantifierKind :: T.Expr -> Maybe Quantifier
quantifierKind (T.Op (C.ArithOp (C.Conj _)) _) = Just ALL
quantifierKind (T.Op (C.ArithOp (C.ConjU _)) _) = Just ALL
quantifierKind (T.Op (C.ArithOp (C.Disj _)) _) = Just EX
quantifierKind (T.Op (C.ArithOp (C.DisjU _)) _) = Just EX
quantifierKind _ = Nothing -- FIXME(ChAoS): Implement all quantifiers.
