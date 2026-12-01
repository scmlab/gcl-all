{-# LANGUAGE OverloadedStrings #-}

module Test.Dig (tests) where

import Data.List (isInfixOf)
import Data.Text (Text)
import qualified Data.Text as Text
import Error (Error)
import Server.FileState (FileState)
import Server.Load (loadAndDig, parseAndDig)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "Hole digging"
    [ testCase "? in a declaration's array interval" $
        digs
          ["con N : Int", "var A : array [0 .. N + ?) of Int", "{ True }"]
          ["con N : Int", "var A : array [0 .. N + {! !}) of Int", "{ True }"],
      testCase "? in the lower and upper endpoints of nested array intervals and in a declaration prop" $
        digs
          ["var A : array (? .. 3] of array [0 .. ?) of Int { A[0][0] > ? }", "{ True }"]
          ["var A : array ({! !} .. 3] of array [0 .. {! !}) of Int { A[0][0] > {! !} }", "{ True }"],
      testCase "? in an array interval in a value signature" $
        digs
          ["{:", "  g : array [0 .. ?) of Int", "  g i = i", ":}", "{ True }"]
          ["{:", "  g : array [0 .. {! !}) of Int", "  g i = i", ":}", "{ True }"],
      testCase "? in an array interval in a constructor field" $
        digs
          ["{:", "  data P = C (array [0 .. ?) of Int)", ":}", "{ True }"]
          ["{:", "  data P = C (array [0 .. {! !}) of Int)", ":}", "{ True }"],
      testCase "? in an array interval inside a function type" $ do
        -- The type checker rejects arrays inside function types, so only
        -- check that loading finishes without hitting the 'HoleQM' error.
        _ <-
          digsTo
            ["{:", "  f : Int -> (array [0 .. ?) of Int)", "  f x = f x", ":}", "{ True }"]
            ["{:", "  f : Int -> (array [0 .. {! !}) of Int)", "  f x = f x", ":}", "{ True }"]
        pure ()
    ]

-- | Like 'digsTo', and the dug program loads.
digs :: [Text] -> [Text] -> Assertion
digs before after = do
  loaded <- digsTo before after
  _ <- expectRight loaded
  pure ()

-- | Digging rewrites every @?@ in @before@, giving @after@, and no @?@ is left.
-- The load result is evaluated before it is returned, so a @?@ that reached
-- 'toAbstract' would already have failed the test.
digsTo :: [Text] -> [Text] -> IO (Either Error FileState)
digsTo before after = do
  let source = Text.unlines before
  (dig, concrete) <- expectRight (parseAndDig "test.gcl" source)
  fmap snd dig @?= Just (Text.unlines after)
  -- The derived Show instance covers every constructor, so this check does
  -- not rely on 'collectHole' reaching the hole.
  assertBool "HoleQM left after digging" (not ("HoleQM" `isInfixOf` show concrete))
  (_, loaded) <- expectRight (loadAndDig "test.gcl" source)
  case loaded of
    Left _ -> pure loaded
    Right _ -> pure loaded

expectRight :: (Show e) => Either e a -> IO a
expectRight (Right value) = pure value
expectRight (Left err) = assertFailure (show err) >> fail "expected Right"
