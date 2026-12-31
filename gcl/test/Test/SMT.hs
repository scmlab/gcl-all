{-# LANGUAGE OverloadedStrings #-}

module Test.SMT (tests) where

import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import GCL.SMT.Proof (evaluateAsString)
import GCL.WP.Types (PO (..))
import Server.FileState (FileState (..))
import Server.Load (loadAndDig)
import Server.Refine (refineHoleAndDig, updateHoleExprs)
import Syntax.Typed.Reduce4 (reduceAll)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "SMT" [exponents, cases, binders, globalProperties, solverErrors]

-- The timeout is for regressions, which would compute a huge power.
exponents :: TestTree
exponents =
  localOption (mkTimeout 30000000) $
    testGroup
      "exponents"
      [ testCase "negative exponents are unknown" $ do
          prove "{ 2^(-1) = 0 }" >>= (@?= negative)
          prove "{ 2^(2 - 3) = 0 }" >>= (@?= negative)
          prove "var x : Int\n{ x^(-1) = x }" >>= (@?= negative),
        testCase "exponents do not wrap around at 32 bits" $ do
          prove "{ 2^4294967296 = 1 }" >>= (@?= tooLarge)
          prove "{ 2^(-4294967295) = 2 }" >>= (@?= negative),
        testCase "exponents are supported from 0 to 1000" $ do
          prove "{ 2^0 = 1 }" >>= assertProved
          prove "{ 2^1000 > 0 }" >>= assertProved
          prove "con C : Int { C = 2^1000 }\n{ C > 0 }" >>= assertProved
          prove "{ 2^1001 > 0 }" >>= (@?= tooLarge),
        testCase "hypotheses with unsupported exponents are skipped" $ do
          prove "con C : Int { C > 5 && 2^1001 > 0 }\n{ C > 3 }" >>= assertProved
          prove "con C : Int { C > 5 && 2^(-1) = 0 }\n{ C > 3 }" >>= assertProved
          prove "con C : Int { C > 5 && 2^(2 * 600 - 1) > 0 }\n{ C > 3 }" >>= assertProved
          prove "con C : Int { C > 5 && 2^(2002 / 2) > 0 }\n{ C > 3 }" >>= assertProved
          prove "con C : Int { C > 5 && 2^(2^10) > 0 }\n{ C > 3 }" >>= assertProved
          prove "var y : Int\n{ y = 2^(-1) }\nskip\n{ True }" >>= assertProved,
        -- Computing the exponent from the left, as far as C, would take seconds.
        localOption (mkTimeout 2000000) $
          testCase "hypotheses with variables in exponents are skipped without computing them" $
            prove "con C : Int { C > 5 && 2^(2^(((2^1000)^1000)^1000) + C) > 0 }\n{ C > 3 }" >>= assertProved
      ]
  where
    negative = "Unknown.\n\nThe SMT solver cannot handle negative exponents."
    tooLarge = "Unknown.\n\nThe SMT solver cannot handle exponents larger than 1000."

cases :: TestTree
cases =
  testGroup
    "case expressions"
    [ testCase "Boolean clauses" $ do
        prove (greater "= 1") >>= assertProved
        prove (greater "= 0") >>= assertFalsifiable,
      testCase "the first matching clause wins" $
        prove (caseOfA "a = 0" ["0 -> 1", "0 -> 2", "_ -> 3"] "= 1") >>= assertProved,
      testCase "a binder stands for the scrutinee, only in its clause" $ do
        prove (caseOfA "b = 7 && a = 3" ["0 -> 9", "b -> b"] "= 3 && b = 7") >>= assertProved
        prove (caseOfA "a = 3" ["0 -> 9", "b -> b"] "= 3 && b = 3") >>= assertFalsifiable,
      testCase "a variable first seen in a clause is the same one outside" $
        prove (caseOfA "a = 1" ["0 -> 0", "n -> b + n"] "= b + 1") >>= assertProved,
      testCase "clauses that do not cover every value are unknown" $ do
        prove (caseOfA "a = 0" ["0 -> 1", "1 -> 1"] "= 1") >>= (@?= notCovered)
        prove "var p : Bool\n{ p }\nskip\n{ case p of\n    True -> True }" >>= (@?= notCovered)
        prove "var a : Int\n{ (case a of\n    0 -> 1) = 1 && a > 5 }\nskip\n{ a > 3 }" >>= assertProved,
      testCase "clauses that never apply are ignored" $ do
        prove "var x, y : Int\n{ True }\nskip\n{ (case x > y of\n    True -> 1\n    False -> 1\n    _ -> 2^(-1)) = 1 }" >>= assertProved
        prove (caseOfA "True" ["0 -> 1", "n -> 1", "5 -> 2^(-1)"] "= 1") >>= assertProved
        prove (caseOfA "True" ["0 -> 1", "n -> 2", "5 -> 2^(-1)"] "= 1") >>= assertFalsifiable
        prove "var a : Int\n{ (case a of\n    0 -> 1\n    n -> n\n    _ -> 2^(-1)) = 7 }\nskip\n{ a = 7 }" >>= assertProved
        prove (caseOfA "True" ["0 -> 1", "0 -> 2^(-1)", "_ -> 1"] "= 1") >>= assertProved
        -- The definition uses up the only step, so the case is not reduced.
        proveWithin 1 "var x : Int\nvar c : Char\n{:\nt : Bool\nt = True\n:}\n{ t ∧ (case c of\n    _ -> x\n    'a' -> 0) = 7 }\nskip\n{ x = 7 }" >>= assertProved
        -- The unsupported clause comes first here, so it does apply.
        prove (caseOfA "True" ["0 -> 2^(-1)", "_ -> 1"] "= 1") >>= (@?= "Unknown.\n\nThe SMT solver cannot handle negative exponents."),
      testCase "constructor patterns are unknown" $
        prove "{:\ndata Color = Red | Green\nf : Color -> Int\nf c = case c of\n    Red -> 0\n    Green -> 1\n:}\n{ True }\nskip\n{ f Red = 0 }"
          >>= (@?= "Unknown.\n\nThe SMT solver cannot handle this kind of pattern."),
      testCase "recursive definitions" $ do
        prove (summation "True" "sum 0 = 0") >>= assertProved
        prove (summation "True" "sum 0 = 1") >>= assertFalsifiable
        -- Unfolding never ends for these, even for sum 3: 3 - 1 is not computed.
        prove (summation "True" "sum 3 = 6") >>= assertProved
        prove (summation "True" "sum 3 = 7") >>= (@?= unfinished)
        prove (summation "N = 3" "sum N = 6") >>= assertProved
        prove (summation "N >= 0" "sum N >= 0") >>= (@?= unfinished),
      testCase "a recursive definition after an assignment is unknown" $ do
        let program goal = "var n, a : Int\n{:\nsum : Int -> Int\nsum k = case k of\n    0 -> 0\n    m -> m + sum (m - 1)\n:}\n{ a > 5 }\nn := 3\n{ " <> goal <> " }"
        prove (program "sum n = 6")
          >>= (@?= "Unknown.\n\nThe SMT solver cannot handle a pending substitution. After an assignment, a hole or a recursive definition can leave one.")
        -- As a hypothesis, it is omitted.
        prove (program "sum n = 6 ⇒ a > 3") >>= assertProved,
      testCase "a definition without arguments that is left is unknown" $ do
        let program = "{:\nc : Int\nc = 5\n:}\n{ True }\nskip\n{ c > 3 }"
        proveWithin 1 program >>= assertProved
        proveWithin 0 program >>= (@?= unfinished)
    ]
  where
    greater result = "var x, y : Int\n{ x > y }\nskip\n{ (case x > y of\n    True -> 1\n    False -> 0) " <> result <> " }"
    caseOfA before clauses after =
      "var a, b : Int\n{ " <> before <> " }\nskip\n{ (case a of" <> Text.concat (map ("\n    " <>) clauses) <> ") " <> after <> " }"
    summation before after =
      "con N : Int\n{:\nsum : Int -> Int\nsum n = case n of\n    0 -> 0\n    m -> m + sum (m - 1)\n:}\n{ " <> before <> " }\nskip\n{ " <> after <> " }"
    notCovered = "Unknown.\n\nThe SMT solver cannot handle a case expression that does not cover every value."

binders :: TestTree
binders =
  testGroup
    "binders"
    [ testCase "a quantifier hides a variable of the same name" $ do
        prove "var i : Int\n{ i = 0 }\nskip\n{ ⟨ ∀ i : True : i = 0 ⟩ }" >>= assertFalsifiable
        prove "var i : Int\n{ i = 5 }\nskip\n{ ⟨ ∀ i : i > 0 : i > 0 ⟩ ∧ i = 5 }" >>= assertProved
        prove "var i : Int\n{ ⟨ ∃ i : True : i = 0 ⟩ }\nskip\n{ i = 0 }" >>= assertFalsifiable,
      testCase "a quantifier hides an outer binder of the same name" $ do
        prove "{ True }\nskip\n{ ⟨ ∀ i : i = 0 : ⟨ ∀ i : True : i = 0 ⟩ ⟩ }" >>= assertFalsifiable
        prove "var a : Int\n{ a > 5 }\nskip\n{ case a of\n    1 -> True\n    i -> ⟨ ∀ i : True : i = a ⟩ }" >>= assertFalsifiable,
      testCase "a quantifier in a definition hides a variable of the same name" $
        prove "var i : Int\n{:\nallEq : Int -> Bool\nallEq n = ⟨ ∀ i : True : i = n ⟩\n:}\n{ i = 0 }\nskip\n{ allEq 0 }" >>= assertFalsifiable,
      testCase "the type of a binder can come from the parameter of a definition" $
        prove "{:\nsame : Int -> Bool\nsame n = ⟨ ∀ i : i = n : i = n ⟩\n:}\n{ True }\nskip\n{ same 3 }" >>= assertProved,
      testCase "quantifiers over functions are unknown" $
        prove "var f : Int -> Int\n{ True }\nskip\n{ ¬ (f 0 = 0) ∨ ⟨ ∀ f : True : f 0 = 0 ⟩ }"
          >>= (@?= "Unknown.\n\nThe SMT solver cannot handle quantifiers over functions."),
      testCase "a variable first seen in a quantifier is the same one outside" $
        prove "var x : Int\n{ ⟨ ∃ j : j = 0 : x = 0 ⟩ }\nskip\n{ x = 0 }" >>= assertProved
    ]

globalProperties :: TestTree
globalProperties =
  testGroup
    "global properties"
    [ testCase "an unfinished global property cannot establish a counterexample" $ do
        let declaration = "con N, C : Int { C = N }"
        proveWithin 1 (program declaration "C = 7") >>= (@?= unfinished)
        proveWithin 2 (program declaration "C = 7") >>= assertProved
        proveWithin 1 (program declaration "C = C") >>= assertProved,
      testCase "a refined global property can also reach the reduction limit" $ do
        let source = program "con C : Int { {! C = N !} }" "C = 7"
        fs <- loadProgram source
        -- The property is elaborated in both the declaration and the global list.
        case fsHoles fs of
          hole : _ -> do
            (_, _, result) <- expectRight (refineHoleAndDig "test.gcl" hole source (fsTIState fs))
            (_, replacement, _, _) <- expectRight result
            let refined = updateHoleExprs hole replacement [] fs
            proveFileState 1 refined >>= (@?= unfinished)
            proveFileState 2 refined >>= assertProved
          [] -> assertFailure "expected an expression hole"
    ]
  where
    program declaration conclusion =
      declaration <> "\n{:\nN : Int\nN = next\nnext : Int\nnext = 7\n:}\n{ True }\nskip\n{ " <> conclusion <> " }"

solverErrors :: TestTree
solverErrors =
  testGroup
    "solver errors"
    [ testCase "an error from the solver is unknown" $ do
        -- SBV uses names like s1 for its own variables.
        result <- prove "con a, b : Int\nvar s1 : Int -> Int\n{ a = 3 }\nskip\n{ s1 a = s1 a + b - b }"
        assertBool result ("Unknown.\n\nThe SMT solver reported an error." `isPrefixOf` result)
    ]

unfinished :: String
unfinished = "Unknown.\n\nSome definitions were not fully unfolded, and the result does not establish whether the original proof obligation holds."

-- | Needs z3 on the PATH. Without it, the result is an error, not a proof.
assertProved :: String -> Assertion
assertProved = (@?= "Q.E.D.")

assertFalsifiable :: String -> Assertion
assertFalsifiable result = assertBool result ("Falsifiable" `isPrefixOf` result)

-- | The SMT result of the only proof obligation of a program. The solver gets
--   more time than in the server, so that a slow CI machine does not time out.
prove :: Text -> IO String
prove = proveWithin 100

-- | The same, with a limit on the reduction steps.
proveWithin :: Int -> Text -> IO String
proveWithin limit text = loadProgram text >>= proveFileState limit

proveFileState :: Int -> FileState -> IO String
proveFileState limit fs = case fsProofObligations fs of
  [po] ->
    let reduce = reduceAll limit (fsDefinitions fs)
     in evaluateAsString 10000 (map reduce (fsGlobalProps fs)) (reduce (poPred po))
  _ -> assertFailure "expected a program with one proof obligation"

loadProgram :: Text -> IO FileState
loadProgram source = do
  (_, result) <- expectRight (loadAndDig "test.gcl" source)
  expectRight result

expectRight :: (Show e) => Either e a -> IO a
expectRight = either (assertFailure . show) pure
