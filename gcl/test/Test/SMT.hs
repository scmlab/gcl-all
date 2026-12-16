{-# LANGUAGE OverloadedStrings #-}

module Test.SMT (tests) where

import Data.List (isInfixOf)
import Data.Text (Text)
import GCL.SMT.Proof (evaluateAsString)
import GCL.WP.Types (PO (..))
import Server.FileState (FileState (..))
import Server.Load (loadAndDig)
import Test.Tasty (TestTree, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit

-- The timeout is for regressions, which would compute a huge power.
tests :: TestTree
tests =
  localOption (mkTimeout 10000000) $
    testGroup
      "SMT exponents"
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

-- | CI runs the tests without z3. There, getting as far as starting the solver
--   has to be enough.
assertProved :: String -> Assertion
assertProved result =
  assertBool result (result == "Q.E.D." || "Unable to locate executable for Z3" `isInfixOf` result)

-- | The SMT result of the only proof obligation of a program.
prove :: Text -> IO String
prove text = case loadAndDig "test.gcl" text of
  Right (_, Right fs)
    | [po] <- fsProofObligations fs -> evaluateAsString 2000 (fsGlobalProps fs) (poPred po)
  _ -> assertFailure "expected a program with one proof obligation"
