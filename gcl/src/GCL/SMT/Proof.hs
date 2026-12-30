{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}

module GCL.SMT.Proof (evaluateAsString) where

import Control.Exception (ErrorCall, catch)
import Control.Monad (forM_)
import Control.Monad.Except (MonadError (..))
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (runExceptT)
import Control.Monad.Trans.State.Lazy (evalStateT, get, put)
import Data.Either (isLeft)
import Data.List (find, inits, nubBy)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.SBV
  ( Kind (KBool, KChar, KUnbounded),
    SBool,
    SMTReasonUnknown (UnknownTimeOut),
    SMTResult (Unknown),
    ThmResult (..),
  )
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
    svTrue,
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
import qualified Syntax.Typed.Types as T

runProof :: Integer -> T.Expr -> IO (Either String ThmResult)
runProof timeoutMs expr =
  catch
    ( runExceptT $ Trans.prove $ do
        Trans.setTimeOut timeoutMs
        result <- evalStateT (buildProof expr) mempty
        case result of
          SVal v -> return $ toBool v
          SFunc _ -> lift $ throwError "Expected a predicate value, not a function"
    )
    (\e -> return $ Left $ show (e :: ErrorCall))
  where
    toBool :: SVal -> SBool
    toBool = SBV

-- | The last argument is a result of 'reduceAll': 'Left' means that its
--   definitions are not fully unfolded. Global properties contain none.
--   A non-positive millisecond budget skips the solver entirely.
evaluateAsString :: Integer -> [T.Expr] -> Either T.Expr T.Expr -> IO String -- XXX: merging `Either` to a `String` is probably a bad idea
evaluateAsString timeoutMs globalProps reduced
  | timeoutMs <= 0 = return "Timeout"
  | otherwise = do
      let (expr', stripped) = stripImplies (Op.implies (Op.conjunct globalProps) (either id id reduced))
      result <- runProof timeoutMs expr'
      return $ case result of
        Left err -> "Unknown.\n\n" <> err
        Right (ThmResult (Unknown _ UnknownTimeOut)) -> "Timeout"
        Right proofResult
          -- A counterexample may rely on an assumption that was stripped.
          | stripped && show proofResult /= "Q.E.D." ->
              "Unknown.\n\nSome hypotheses were omitted\
              \, and the result does not establish whether the original proof obligation holds."
          -- The solver takes a definition that is left for an arbitrary value.
          | isLeft reduced && show proofResult /= "Q.E.D." ->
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
hasStripTarget = anyExpr (\e -> unsupportedClauses e || unsupportedQuantifier e || isApplication e || unsupportedPower e)
  where
    unsupportedClauses (T.Case _ clauses _) = isJust (clausesError (reachable clauses))
    unsupportedClauses _ = False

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

    hasSymbolic = anyExpr isVariable
    isVariable T.Var {} = True
    isVariable T.Const {} = True
    isVariable _ = False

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

anyExpr :: (T.Expr -> Bool) -> T.Expr -> Bool
anyExpr predicate expr =
  predicate expr || case expr of
    T.App function argument _ -> visit function || visit argument
    T.Chain chain -> visitChain chain
    T.Lam _ _ body _ -> visit body
    T.Tuple elements -> any visit elements
    T.OutT _ inner -> visit inner
    T.Quant op _ condition body _ -> any visit [op, condition, body]
    T.ArrIdx array index _ -> visit array || visit index
    T.ArrUpd array index value _ -> any visit [array, index, value]
    T.Case value clauses _ -> visit value || any (\(T.CaseClause _ body) -> visit body) (reachable clauses)
    T.Subst body redexes -> visit body || any (visit . snd) redexes
    _ -> False
  where
    visit = anyExpr predicate
    visitChain (T.Pure operand) = visit operand
    visitChain (T.More chain _ _ operand) = visitChain chain || visit operand

isImplication, isConjunction :: T.Expr -> Bool
isImplication (T.Op (C.ArithOp (C.Implies _)) _) = True
isImplication (T.Op (C.ArithOp (C.ImpliesU _)) _) = True
isImplication _ = False
isConjunction (T.Op (C.ArithOp (C.Conj _)) _) = True
isConjunction (T.Op (C.ArithOp (C.ConjU _)) _) = True
isConjunction _ = False

instance ProofBuilder T.Expr where
  buildProof (T.Lit lit _ _) = return $ convert lit
  buildProof (T.Var name ty _) = genVariable ALL name ty
  buildProof (T.Const name ty _) = genVariable ALL name ty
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
    (condExpr', expr') <- withBinders (map fst bounds) $ do
      forM_ bounds $ \(name, ty) -> do
        variable <- genVariable quant name ty
        case variable of
          SVal _ -> return ()
          -- Uninterpreted functions with the same name are the same function.
          SFunc _ -> throwError "The SMT solver cannot handle quantifiers over functions."
      (,) <$> buildProof condExpr <*> buildProof expr
    case (condExpr', expr') of
      (SVal condVal, SVal exprVal) -> return $ convert $ case quant of
        ALL -> svNot condVal `svOr` exprVal
        EX -> condVal `svAnd` exprVal
      _ -> throwError $ "Not a valid quantifier expression"
  buildProof (T.Case scrutinee allClauses _) = do
    let clauses = reachable allClauses
    mapM_ throwError (clausesError clauses)
    value <- buildProof scrutinee
    branches <- mapM (buildClause value) clauses
    -- The first match wins. The clauses are exhaustive, so the last one needs no guard.
    return $ SVal $ snd $ foldr1 (\(guard', body) (_, rest) -> (guard', svIte guard' body rest)) branches
  buildProof expr = throwError $ "Unsupported expression: " ++ show expr

-- | When a clause applies, and its body. A binder stands for the scrutinee.
buildClause :: SValue -> T.CaseClause -> BuildState (SVal, SVal)
buildClause value (T.CaseClause pattern' body) = case pattern' of
  A.PattLit lit -> do
    guard' <- lift2' svEqual value (convert lit)
    (,) <$> asVal guard' <*> bodyVal
  A.PattWildcard _ -> (,) svTrue <$> bodyVal
  A.PattBinder name -> withBinders [name] $ do
    get >>= put . Map.insert name value
    (,) svTrue <$> bodyVal
  _ -> throwError unsupportedPattern
  where
    bodyVal = buildProof body >>= asVal

-- | The clauses that can apply: up to where they cover every value, without
--   repeated patterns.
reachable :: [T.CaseClause] -> [T.CaseClause]
reachable clauses = fromMaybe distinct (find (isNothing . clausesError) (inits distinct))
  where
    distinct = nubBy (\(T.CaseClause p _) (T.CaseClause q _) -> p == q) clauses

-- | Why the clauses are not supported, or 'Nothing' if they are.
clausesError :: [T.CaseClause] -> Maybe String
clausesError clauses
  | not (all supported patterns) = Just unsupportedPattern
  | any irrefutable patterns || all (\b -> A.PattLit (A.Bol b) `elem` patterns) [True, False] = Nothing
  | otherwise = Just "The SMT solver cannot handle a case expression that does not cover every value."
  where
    patterns = [pattern' | T.CaseClause pattern' _ <- clauses]

    supported (A.PattLit (A.Chr _)) = False
    supported (A.PattLit _) = True
    supported pattern' = irrefutable pattern'

    irrefutable (A.PattBinder _) = True
    irrefutable (A.PattWildcard _) = True
    irrefutable _ = False

unsupportedPattern :: String
unsupportedPattern = "The SMT solver cannot handle this kind of pattern."

-- | Run an action in the scope of these binders, which hide outer variables of
--   the same name. Free variables that the action meets first are kept, so that
--   later occurrences refer to the same ones.
withBinders :: [C.Name] -> BuildState a -> BuildState a
withBinders names action = do
  outer <- get
  put (foldr Map.delete outer names)
  result <- action
  inner <- get
  put (foldr (\name -> Map.alter (const (Map.lookup name outer)) name) inner names)
  return result

genVariable :: Quantifier -> C.Name -> A.Type -> BuildState SValue
genVariable quant name@(C.Name t _) ty = do
  vars <- get
  case Map.lookup name vars of
    Just var -> lift $ return var
    Nothing -> case ty of
      A.TBase base _ -> do
        lit <- mkFreshSymVar quant base (Text.unpack t)
        put (Map.insert name lit vars)
        lift $ return lit
      A.TApp (A.TApp (A.TOp (C.Arrow _)) _ _) _ _ -> do
        mkUninterpretedFunc (Text.unpack t) ty
      _ -> throwError "Unsupported type lookup"

mkUninterpretedFunc :: String -> A.Type -> BuildState SValue
mkUninterpretedFunc name = build []
  where
    build :: [SVal] -> A.Type -> BuildState SValue
    build collected (A.TApp (A.TApp (A.TOp (C.Arrow _)) _argTy _) retTy _) =
      return $ SFunc $ \arg -> do
        arg' <- asVal arg
        build (arg' : collected) retTy
    build collected (A.TBase base _) =
      return $ SVal $ svUninterpreted (baseTyToKind base) name (UINone True) (reverse collected)
    build _ ty =
      throwError $ "Unsupported uninterpreted function type layer: " ++ show ty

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

mkFreshSymVar :: Quantifier -> A.TBase -> String -> BuildState SValue
mkFreshSymVar quant baseTy name = convert <$> var
  where
    var :: BuildState SVal
    var = Trans.symbolicEnv >>= liftIO . svMkSymVar (NonQueryVar $ Just quant) kind (Just name)

    kind :: Kind
    kind = case baseTy of
      A.TInt -> KUnbounded
      A.TBool -> KBool
      A.TChar -> KChar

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
