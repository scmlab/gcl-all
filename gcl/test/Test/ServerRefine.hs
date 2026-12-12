{-# LANGUAGE OverloadedStrings #-}

module Test.ServerRefine (tests) where

import qualified Data.Text as Text
import Server.FileState (FileState (..))
import Server.Load (loadAndDig)
import Server.Refine (refineAndDig)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Server refine"
    [ -- The spec is what loading digs from a `?` statement.
      testCase "refining a spec with no statements" $ do
        let source = Text.unlines ["var x : Int", "{ True }", "[!", "", "!]", "{ True }"]
        (_, loaded) <- expectRight (loadAndDig "test.gcl" source)
        fs <- expectRight loaded
        case fsSpecifications fs of
          [spec] -> do
            (impl, _, result) <- expectRight (refineAndDig "test.gcl" (fsIdCount fs) spec source)
            impl @?= "\n\n"
            fragment <- expectRight result
            length (fsSpecifications fragment) @?= 0
            length (fsHoles fragment) @?= 0
            length (fsProofObligations fragment) @?= 1
          _ -> assertFailure "expected one specification"
    ]

expectRight :: (Show e) => Either e a -> IO a
expectRight (Right value) = pure value
expectRight (Left err) = assertFailure (show err) >> fail "expected Right"
