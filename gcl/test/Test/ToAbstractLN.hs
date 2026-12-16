{-# LANGUAGE OverloadedStrings #-}

module Test.ToAbstractLN (tests) where

import Control.Monad (void)
import Control.Monad.Except (runExcept)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State (evalStateT)
import Data.Text (Text)
import qualified Data.Text as Text
import Pretty.AbstractLN ()
import qualified Prettyprinter as Pretty
import qualified Syntax.AbstractLN as A
import Syntax.Common (nameToText)
import qualified Syntax.Common.BuiltInOp as B
import Syntax.Concrete.Instances.ToAbstractLN (ScopeError (..), toAbstract)
import qualified Syntax.Parser as Parser
import Test.Tasty
import Test.Tasty.HUnit

tests :: TestTree
tests =
  testGroup
    "ToAbstractLN"
    [ -- {:
      --   x = 1
      --   f x = x
      -- :}
      --
      -- The parameter x of f shadows the global value x, so the x in the
      -- body of f must be the bound variable (BName 0), not FName "x".
      testCase "local parameter shadows a global value" $ do
        prog <- convert (Text.unlines ["{:", "  x = 1", "  f x = x", ":}"])
        body <- lookupVal "f" prog
        case body of
          A.Lam _ (A.Var v _) _ -> v @?= A.BName 0
          other -> assertFailure ("unexpected shape: " ++ show other),
      -- {:
      --   f 0 y = y
      -- :}
      --
      -- 0 是 refutable pattern，不是單純的 binder，因此 f 會 desugar 成
      -- 兩層 lambda 加 case。
      -- 為了說明 scope，將兩個 lambda 的參數稱為 arg1 和 arg2：
      --
      --   f = \arg1 -> \arg2 ->
      --         case (arg1, arg2) of
      --           (0, y) -> y
      --
      -- BName 依目前位置的 scope，從最靠近的 binder 開始，以 0 編號：
      --   scrutinee (arg1, arg2)：BName 0 = arg2，BName 1 = arg1。
      --   branch body y：BName 0 = pattern 的 y，BName 1 = arg2，
      --                  BName 2 = arg1。
      --
      -- Scrutinee 尚未進入 pattern 的 scope；進入 branch body 時，
      -- pattern 只新增 y 這個 binder，字面值 0 不建立 binder。
      -- 本 test 檢查 scrutinee，因此期望 (BName 1, BName 0)。
      testCase "pattern-matching definition scrutinizes arguments in order" $ do
        prog <- convert (Text.unlines ["{:", "  f 0 y = y", ":}"])
        body <- lookupVal "f" prog
        case body of
          A.Lam _ (A.Lam _ (A.Case scrutinee _ _) _) _ ->
            case scrutinee of
              A.App (A.App (A.Lit (A.Op B.Pr) _) (A.Var v1 _) _) (A.Var v2 _) _ ->
                (v1, v2) @?= (A.BName 1, A.BName 0)
              other -> assertFailure ("unexpected scrutinee: " ++ show other)
          other -> assertFailure ("unexpected shape: " ++ show other),
      -- con N : Int
      -- { case N of _ -> N }
      --
      -- Wildcard _ 不建立 binder，所以 branch body 和 scrutinee 在同一個
      -- scope，兩處的 N 都是 BName 0。
      -- 若把 _ 當成 binder，body 的 N 會變成 BName 1，指向不存在的 binder。
      testCase "wildcard pattern does not shift indices in the branch body" $ do
        prog <- convert (Text.unlines ["con N : Int", "{ case N of _ -> N }"])
        case A.prog prog of
          [A.Assert (A.Case _ [(_, A.Var v _)] _) _] -> v @?= A.BName 0
          other -> assertFailure ("unexpected shape: " ++ show other),
      -- {:
      --   data P = C Int Int
      --   g p = case p of
      --     C _ y -> y
      -- :}
      --
      -- Pattern C _ y 只建立 y 這個 binder，_ 不建立 binder。
      -- BName 依目前位置的 scope，從最靠近的 binder 開始，以 0 編號：
      --   branch body y：BName 0 = pattern 的 y，BName 1 = p。
      -- 因此 body 的 y 必須是 BName 0；若是 BName 1 就會指向 p。
      testCase "wildcard before a binder does not shift the binder's index" $ do
        prog <-
          convert
            (Text.unlines ["{:", "  data P = C Int Int", "  g p = case p of", "    C _ y -> y", ":}"])
        body <- lookupVal "g" prog
        case body of
          A.Lam _ (A.Case _ [(_, A.Var v _)] _) _ -> v @?= A.BName 0
          other -> assertFailure ("unexpected shape: " ++ show other),
      -- {:
      --   data P = C Int Int
      --   g p = case p of
      --     C _ _ -> 0
      -- :}
      --
      -- Wildcard _ 不建立 binder，同一個 pattern 裡的多個 _ 也不算重複的
      -- identifier，因此轉換應該成功，不能報 DuplicatedIdentifiers。
      testCase "multiple wildcards in one pattern are not duplicates" $ do
        prog <-
          convert
            (Text.unlines ["{:", "  data P = C Int Int", "  g p = case p of", "    C _ _ -> 0", ":}"])
        body <- lookupVal "g" prog
        case body of
          A.Lam _ (A.Case _ [(_, A.Lit (A.Num 0) _)] _) _ -> return ()
          other -> assertFailure ("unexpected shape: " ++ show other),
      -- {:
      --   h x x = x
      -- :}
      --
      -- h 的兩個參數都叫 x，是重複的 binder。
      -- 這個定義只有一個 clause，且所有參數 pattern 都是 binder，
      -- 因此直接 desugar 成巢狀 lambda，不需要 case。
      -- 轉換應該報 DuplicatedIdentifiers "x"，而不是讓後面的 x 遮住前面的 x。
      testCase "duplicate parameters are rejected" $ do
        result <- runConvert (Text.unlines ["{:", "  h x x = x", ":}"])
        case result of
          Left (DuplicatedIdentifiers name _) -> name @?= "x"
          other -> assertFailure ("expected DuplicatedIdentifiers, got " ++ show other),
      -- {:
      --   m 0 x x = x
      -- :}
      --
      -- 和上一個例子一樣有重複的 x，但 0 是 refutable pattern，
      -- 因此走 desugar 成 lambda 加 case 的路徑。
      -- 這條路徑也應該報 DuplicatedIdentifiers "x"。
      testCase "duplicate binders beside a refutable pattern are rejected" $ do
        result <- runConvert (Text.unlines ["{:", "  m 0 x x = x", ":}"])
        case result of
          Left (DuplicatedIdentifiers name _) -> name @?= "x"
          other -> assertFailure ("expected DuplicatedIdentifiers, got " ++ show other),
      -- con P, Q : Bool
      -- { P ٭ Q }
      --
      -- ٭ 是 separating conjunction，要轉成 SConj，
      -- 不能變成一般的 conjunction Conj（∧）。
      testCase "separating conjunction stays separating" $ do
        prog <- convert (Text.unlines ["con P, Q : Bool", "{ P ٭ Q }"])
        case A.prog prog of
          [A.Assert (A.App (A.App (A.Lit (A.Op op) _) _ _) _ _) _] -> op @?= B.SConj
          other -> assertFailure ("unexpected shape: " ++ show other),
      testCase "definitions and nested guarded statements use four-space indentation" $ do
        let input =
              Text.unlines
                [ "{:",
                  "  value = 1",
                  ":}",
                  "do True ->",
                  "  if True -> skip",
                  "   | False ->",
                  "     skip",
                  "     abort",
                  "  fi",
                  "  skip",
                  " | False ->",
                  "   skip",
                  "   abort",
                  "od"
                ]
        formatted <- prettyRoundTrip input
        let outputLines = Text.lines formatted
            guardedLines = takeWhile (/= "-- Pragma") (dropWhile (/= "do True ->") outputLines)
        assertBool "definition body is indented by four spaces" ("    value = 1" `elem` outputLines)
        guardedLines
          @?= [ "do True ->",
                "    if True -> skip",
                "        | False ->",
                "            skip",
                "            abort",
                "    fi",
                "    skip",
                "    | False ->",
                "        skip",
                "        abort",
                "od"
              ],
      testCase "wrapped quantifier binders are indented inside an assertion" $ do
        let input = "{ ⟨ # firstIndex secondIndex thirdIndex fourthIndex fifthIndex sixthIndex seventhIndex eighthIndex : True : True ⟩ }"
        formatted <- prettyRoundTrip input
        assertBool "wrapped binder starts six spaces in" ("      secondIndex" `elem` Text.lines formatted),
      testCase "comparison chains keep nested operands grouped" $ do
        let assertions =
              [ "{ a < b <= c }",
                "{ (p = q) = r }",
                "{ p = (q = r) }",
                "{ (p = q) = (r = s) }",
                "{ p = q = (r = s) }",
                "{ (p && q) = r }",
                "{ p = (q && r) }",
                "{ a + 1 < b * 2 <= c }"
              ]
            input = Text.unlines (["var a, b, c : Int", "var p, q, r, s : Bool"] ++ assertions)
        formatted <- prettyRoundTrip input
        filter (Text.isPrefixOf "{ ") (Text.lines formatted) @?= assertions
    ]

prettyRoundTrip :: Text -> IO Text
prettyRoundTrip input = do
  program <- convert input
  let formatted = Text.pack (show (Pretty.pretty program))
  void (convert formatted)
  pure formatted

convert :: Text -> IO A.Program
convert src = do
  result <- runConvert src
  case result of
    Left err -> assertFailure ("scope error: " ++ show err)
    Right prog -> return prog

runConvert :: Text -> IO (Either ScopeError A.Program)
runConvert src = case Parser.scanAndParse Parser.program "<test>" src of
  Left err -> assertFailure ("parse error: " ++ show err)
  Right concrete ->
    return (runExcept (evalStateT (runReaderT (toAbstract concrete) ([], [], False, [])) 0))

lookupVal :: Text -> A.Program -> IO A.Expr
lookupVal name prog =
  case [e | (n, _, Just e) <- A.vals prog, nameToText n == name] of
    [e] -> return e
    es -> assertFailure ("expected one definition of " ++ show name ++ ", got " ++ show (length es))
