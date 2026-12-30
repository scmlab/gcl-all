{-# LANGUAGE OverloadedStrings #-}

module Test.ToAbstractLN (tests) where

import Control.Monad (forM_, void)
import Control.Monad.Except (runExcept)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State (evalStateT)
import Data.List (nub)
import Data.Text (Text)
import qualified Data.Text as Text
import GCL.Range (maybeRangeOf, mkPos, mkRange)
import Pretty.AbstractLN ()
import qualified Prettyprinter as Pretty
import qualified Syntax.AbstractLN as A
import Syntax.AbstractLN.Scope (freshIds, openQuant, quant)
import Syntax.Common (nameToText)
import qualified Syntax.Common.BuiltInOp as B
import Syntax.Concrete.Instances.ToAbstractLN (ScopeError (..), emptyScopeEnv, toAbstract)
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
          A.Lam _ _ (A.Var v _ _) _ -> v @?= A.BName 0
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
          A.Lam _ _ (A.Lam _ _ (A.Case scrutinee _ _) _) _ ->
            case scrutinee of
              A.App (A.App (A.Lit (A.Op B.Pr) _ _) (A.Var v1 _ _) _ _) (A.Var v2 _ _) _ _ ->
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
          [A.Assert (A.Case _ [(_, A.Var v _ _)] _) _] -> v @?= A.BName 0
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
          A.Lam _ _ (A.Case _ [(_, A.Var v _ _)] _) _ -> v @?= A.BName 0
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
          A.Lam _ _ (A.Case _ [(_, A.Lit (A.Num 0) _ _)] _) _ -> return ()
          other -> assertFailure ("unexpected shape: " ++ show other),
      -- {:
      --   f _ x = x
      --   g x _ = x
      -- :}
      --
      -- 只有一個 clause、參數都是 binder 或 _ 的定義，直接 desugar 成巢狀
      -- lambda，_ 也佔一層 lambda（名字是 ""），只是不能被引用。
      -- f 的 body x 是最內層的 binder，所以是 BName 0。
      -- g 的 body x 要跳過 _ 那層 lambda，所以是 BName 1。
      testCase "each wildcard parameter takes a lambda" $ do
        prog <- convert (Text.unlines ["{:", "  f _ x = x", "  g x _ = x", ":}"])
        f <- lookupVal "f" prog
        case f of
          A.Lam _ _ (A.Lam _ _ (A.Var v _ _) _) _ -> v @?= A.BName 0
          other -> assertFailure ("unexpected shape of f: " ++ show other)
        g <- lookupVal "g" prog
        case g of
          A.Lam _ _ (A.Lam _ _ (A.Var v _ _) _) _ -> v @?= A.BName 1
          other -> assertFailure ("unexpected shape of g: " ++ show other),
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
      -- {:
      --   data T = A
      --   data T = B
      -- :}
      --
      -- 兩個 data type 同名。constructor A、B 的型別都寫成 T，
      -- 分不出是哪一個 T，所以應該報 DuplicatedIdentifiers "T"，
      -- 而不是把兩個 T 都放進 types。
      testCase "duplicate data type names are rejected" $ do
        result <- runConvert (Text.unlines ["{:", "  data T = A", "  data T = B", ":}"])
        case result of
          Left (DuplicatedIdentifiers name _) -> name @?= "T"
          other -> assertFailure ("expected DuplicatedIdentifiers, got " ++ show other),
      -- con P, Q : Bool
      -- { P ٭ Q }
      --
      -- ٭ 是 separating conjunction，要轉成 SConj，
      -- 不能變成一般的 conjunction Conj（∧）。
      testCase "separating conjunction stays separating" $ do
        prog <- convert (Text.unlines ["con P, Q : Bool", "{ P ٭ Q }"])
        case A.prog prog of
          [A.Assert (A.App (A.App (A.Lit (A.Op op) _ _) _ _ _) _ _ _) _] -> op @?= B.SConj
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
        filter (Text.isPrefixOf "{ ") (Text.lines formatted) @?= assertions,
      -- {:
      --   z = 1
      --   z = 2
      -- :}
      --
      -- z 沒有參數，沒有 pattern 可以用來挑 clause，第二個 clause 永遠用不到。
      -- 這是重複定義，轉換應該報 DuplicatedIdentifiers "z"，而不是 crash。
      testCase "a parameterless value defined twice is rejected" $ do
        result <- runConvert (Text.unlines ["{:", "  z = 1", "  z = 2", ":}"])
        case result of
          Left (DuplicatedIdentifiers name _) -> name @?= "z"
          other -> assertFailure ("expected DuplicatedIdentifiers, got " ++ show other),
      -- {:
      --   m 0 = 1
      --   m x y = 2
      -- :}
      --
      -- m 的第一個 clause 有 1 個參數，第二個有 2 個。
      -- 轉換應該報 ClauseArityMismatch "m"，而不是產生一個 case：
      -- scrutinee 是 pair，第一個 clause 的 pattern 卻只有 0。
      testCase "clauses with different numbers of parameters are rejected" $ do
        result <- runConvert (Text.unlines ["{:", "  m 0 = 1", "  m x y = 2", ":}"])
        case result of
          Left (ClauseArityMismatch name _) -> name @?= "m"
          other -> assertFailure ("expected ClauseArityMismatch, got " ++ show other),
      -- con M : Int
      -- con N : Int
      --
      -- M 和 N 的型別都是 Int，只有在原始碼中的位置（range）不同。
      -- Type 的 Eq 不看 range，所以兩個型別應該相等。
      testCase "the same base type at different positions is equal" $ do
        prog <- convert (Text.unlines ["con M : Int", "con N : Int"])
        case A.consts prog of
          [(_, t1), (_, t2)] -> t1 @?= t2
          other -> assertFailure ("unexpected consts: " ++ show other),
      -- a `arr` b `arr` c 應該是 a → (b → c)，和型別裡的 → 一樣向右結合。
      -- 沒有 fixity 宣告時，Haskell 預設 infixl 9，會變成 (a → b) → c。
      -- builtinTypes 用不加括號的連續 `arr` 寫 kind，例如 TPair 的
      -- TType `arr` TType `arr` TType，要靠這個 fixity 才會是 * → (* → *)。
      testCase "arr associates to the right" $
        (A.TType `A.arr` A.TType `A.arr` A.TType) @?= A.arr A.TType (A.arr A.TType A.TType),
      testCase "freshIds gives distinct names" $ do
        let zs = ["x"]
            ys = freshIds zs ["x", "x0"]
        assertBool ("names collide: " ++ show ys) (nub ys == ys)
        assertBool ("names clash with zs: " ++ show ys) (all (`notElem` zs) ys),
      testCase "openQuant returns the names it opened with" $ do
        let zs = ["x"]
            plus = A.Lit (A.Op B.Add) () Nothing
            true = A.Lit (A.Bol True) () Nothing
            (_, ys, _, body) = openQuant zs (quant plus [("x", ())] true (A.fname "x"))
        case ys of
          [y] -> do
            let y' = fst y
            assertBool ("binder clashes with zs: " ++ show y') (y' `notElem` zs)
            body @?= A.fname y'
          _ -> assertFailure ("expected one binder, got " ++ show ys),
      -- {:
      --   inc x = x + 1
      -- :}
      -- var y : Int
      -- y := inc y        -- 拒絕
      -- { y = inc y }     -- 接受
      --
      -- {: :} 的定義只能在 specification 裡使用，statement 不能用。
      testCase "definitions are usable in specifications but not in statements" $ do
        let defs = ["{:", "  inc x = x + 1", ":}", "var y : Int"]
        result <- runConvert (Text.unlines (defs ++ ["y := inc y"]))
        case result of
          Left (SpecOnlyIdentifier name _) -> name @?= "inc"
          other -> assertFailure ("expected SpecOnlyIdentifier, got " ++ show other)
        _ <- convert (Text.unlines (defs ++ ["{ y = inc y }"]))
        return (),
      testCase "declaration types cannot use definition-block types" $ do
        let defs = ["{:", "  data T = A", ":}"]
        forM_ ["con x : T", "var x : T", "var xs : array [0 .. 1) of T"] $ \decl -> do
          result <- runConvert (Text.unlines (defs ++ [decl]))
          case result of
            Left (SpecOnlyIdentifier "T" _) -> return ()
            other -> assertFailure ("expected SpecOnlyIdentifier for " ++ Text.unpack decl ++ ", got " ++ show other),
      testCase "a value definition does not put its name in type scope" $ do
        result <- runConvert (Text.unlines ["{:", "  T = 0", ":}", "con x : T"])
        case result of
          Left (TypeNotInScope "T" _) -> return ()
          other -> assertFailure ("expected TypeNotInScope, got " ++ show other),
      testCase "declaration properties can use definition-block definitions" $ do
        _ <-
          convert
            (Text.unlines ["{:", "  data T = A", "  f : T -> Int", "  f A = 1", ":}", "con x : Int { x = f A }"])
        return (),
      testCase "constructor patterns are usable in specifications but not in statements" $ do
        let defs = ["{:", "  data T = A", ":}", "var y : Int"]
        result <- runConvert (Text.unlines (defs ++ ["y := case y of", "  A -> 1"]))
        case result of
          Left (SpecOnlyIdentifier "A" _) -> return ()
          other -> assertFailure ("expected SpecOnlyIdentifier, got " ++ show other)
        _ <- convert (Text.unlines (defs ++ ["{ case A of A -> True }"]))
        return (),
      testCase "constructor patterns require a data constructor" $ do
        result <- runConvert (Text.unlines ["{:", "  A = 1", "  f A = 2", ":}"])
        case result of
          Left (VarNotInScope "A" _) -> return ()
          other -> assertFailure ("expected VarNotInScope, got " ++ show other),
      -- con a : Int
      -- con M : a
      --
      -- M 的型別 a 是型別變數，不應去查 value 環境裡的 con a，
      -- 應報 TypeNotInScope "a"。
      testCase "type variables do not resolve to value declarations" $ do
        result <- runConvert (Text.unlines ["con a : Int", "con M : a"])
        case result of
          Left (TypeNotInScope name _) -> name @?= "a"
          other -> assertFailure ("expected TypeNotInScope, got " ++ show other),
      -- {:
      --   data L a = Nil | Cons a (L a)
      --   len : L a -> Int
      --   len Nil = 0
      --   len (Cons h t) = 1 + len t
      -- :}
      --
      -- Signature 裡的 a 是自由出現的型別變數（data L a 的 a 只在 L 的
      -- 定義內有效），轉換時視為隱含的 ∀ a，產生 ∀ a . L (BName 0) -> Int。
      -- 若不做隱式量化，查不到型別變數 a 的綁定，會報 TypeNotInScope "a"。
      -- 外層 TForall 沿用整個 signature 的 range（3:9-19），和單型 signature 一致。
      testCase "a list function signature implicitly binds its element type and preserves its range" $ do
        prog <-
          convert $
            Text.unlines
              [ "{:",
                "  data L a = Nil | Cons a (L a)",
                "  len : L a -> Int",
                "  len Nil = 0",
                "  len (Cons h t) = 1 + len t",
                ":}"
              ]
        case A.vals prog of
          [(_, Just ty, _)] -> do
            ty @?= A.tforall ["a"] (A.tapp (A.tfname "L") (A.tbname 0) `A.arr` A.tInt)
            maybeRangeOf ty @?= Just (mkRange (mkPos 3 9) (mkPos 3 19))
          other -> assertFailure ("expected a signature for len, got " ++ show other),
      -- {:
      --   inc : Int -> Int
      --   inc x = x + 1
      -- :}
      --
      -- Signature 沒有型別變數時不包 TForall；Eq 中 TForall [] t 與 t 不相等。
      testCase "a monomorphic signature does not get a forall wrapper" $ do
        prog <- convert (Text.unlines ["{:", "  inc : Int -> Int", "  inc x = x + 1", ":}"])
        case A.vals prog of
          [(_, Just ty, _)] -> ty @?= (A.tInt `A.arr` A.tInt)
          other -> assertFailure ("expected a signature for inc, got " ++ show other),
      -- {:
      --   first : b -> a -> b
      --   first x y = x
      -- :}
      --
      -- 型別變數依第一次出現的順序綁定，得到 ∀ b a。
      -- TForall 以最後一個 binder 為 BName 0，因此 a 是 BName 0，b 是 BName 1。
      -- 兩個 b 必須共用同一個 binder，所以是 BName 1 -> BName 0 -> BName 1。
      -- Type 的 Eq 不比較 TForall 的名稱，因此另外檢查 names。
      testCase "signature binds each type variable once in order of first occurrence" $ do
        prog <- convert (Text.unlines ["{:", "  first : b -> a -> b", "  first x y = x", ":}"])
        case A.vals prog of
          [(_, Just (A.TForall names ty _), _)] -> do
            names @?= ["b", "a"]
            ty @?= (A.tbname 1 `A.arr` A.tbname 0 `A.arr` A.tbname 1)
          other -> assertFailure ("expected a quantified signature for first, got " ++ show other),
      -- {:
      --   data P a b = C a b
      -- :}
      --
      -- Constructor 型別裡的 a、b 應在獨立的 type variable scope 解析，
      -- 產生 ∀ a b . BName 1 -> BName 0 -> P (BName 1) (BName 0)。
      testCase "data constructor type parameters resolve in type scope" $ do
        prog <- convert (Text.unlines ["{:", "  data P a b = C a b", ":}"])
        case [t | (n, t) <- A.constrs prog, nameToText n == "C"] of
          [t] ->
            t
              @?= A.tforall
                ["a", "b"]
                ( A.tbname 1
                    `A.arr` A.tbname 0
                    `A.arr` A.tapp (A.tapp (A.tfname "P") (A.tbname 1)) (A.tbname 0)
                )
          other -> assertFailure ("expected one constructor C, got " ++ show other),
      -- {:
      --   data P a = C b
      -- :}
      --
      -- Constructor field 不做隱式量化，b 不是 P 的參數，應報 TypeNotInScope "b"。
      testCase "constructor fields reject undeclared type variables" $ do
        result <- runConvert (Text.unlines ["{:", "  data P a = C b", ":}"])
        case result of
          Left (TypeNotInScope name _) -> name @?= "b"
          other -> assertFailure ("expected TypeNotInScope, got " ++ show other),
      -- con N : Int
      -- var A : array [0 .. N) of Int   -- 接受
      -- var A : array [0 .. M) of Int   -- 拒絕
      --
      -- AbstractLN 的 array 型別不保留 interval，但 interval 端點裡的名字仍要做 scope check。
      -- N 已宣告，可以使用；M 未定義，應報 VarNotInScope "M"。
      testCase "array intervals in declarations are scope-checked" $ do
        let decls = ["con N : Int"]
        _ <- convert (Text.unlines (decls ++ ["var A : array [0 .. N) of Int"]))
        result <- runConvert (Text.unlines (decls ++ ["var A : array [0 .. M) of Int"]))
        case result of
          Left (VarNotInScope name _) -> name @?= "M"
          other -> assertFailure ("expected VarNotInScope, got " ++ show other),
      -- var A : array [0 .. N) of Int   -- 接受
      -- con N : Int
      --
      -- @SCM: "我比較偏好宣告不用順序的語言…"
      -- 所有 con／var 宣告同時進入同一個 scope，不依宣告先後順序，
      -- 因此 array interval 可以引用寫在後面的宣告。
      testCase "array intervals can refer to later declarations" $ do
        _ <- convert (Text.unlines ["var A : array [0 .. N) of Int", "con N : Int"])
        pure (),
      -- var A : array [0 .. A[0]) of Int   -- 接受
      --
      -- 承上，因為所有 con／var 宣告同時進入同一個 scope，而 ToAbstractLN
      -- 只做 scope check、不檢查宣告間的相依或自我引用，所以 A 在自己的
      -- array interval 裡也算在 scope 內。
      testCase "array intervals can refer to the declared array itself" $ do
        _ <- convert (Text.unlines ["var A : array [0 .. A[0]) of Int"])
        pure (),
      -- con N : Int
      -- var A : array [0 .. {! !}] of Int                          -- 接受
      -- var B : array [{! !} .. N + {! !}) of Int                  -- 接受
      -- var C : array [0 .. ({! !})] of Int                        -- 接受
      -- var D : array [0 .. (case N of x -> x + {! !})) of Int     -- 接受
      -- var E : array [0 .. ⟨ + i : 0 <= i < N : i ⟩) of Int       -- 接受
      -- var A : array [0 .. {! !} + M] of Int                      -- 拒絕
      --
      -- Interval 裡的 ? 會在載入時先被 dig 成 {! !}，所以這裡直接寫 {! !}。
      -- 遇到 hole 時仍要檢查同一個 expression 裡的其他名字，{! !} + M 應報 VarNotInScope "M"。
      -- case 的 binder x 和量詞的 binder i 都要能在各自的 body／range 裡解析。
      testCase "array intervals allow holes and still check names" $ do
        let decls = ["con N : Int"]
        _ <-
          convert $
            Text.unlines
              ( decls
                  ++ [ "var A : array [0 .. {! !}] of Int",
                       "var B : array [{! !} .. N + {! !}) of Int",
                       "var C : array [0 .. ({! !})] of Int",
                       "var D : array [0 .. (case N of x -> x + {! !})) of Int",
                       "var E : array [0 .. ⟨ + i : 0 <= i < N : i ⟩) of Int"
                     ]
              )
        result <- runConvert (Text.unlines (decls ++ ["var A : array [0 .. {! !} + M] of Int"]))
        case result of
          Left (VarNotInScope name _) -> name @?= "M"
          other -> assertFailure ("expected VarNotInScope, got " ++ show other),
      -- con N : Int
      -- {:
      --   data P = C (array [0 .. N) of Int)   -- 接受
      --   data P = C (array [0 .. M) of Int)   -- 拒絕
      -- :}
      --
      -- Constructor field 的 array interval 也看得到 con／var 宣告。
      -- N 可以使用；M 未定義，應報 VarNotInScope "M"。
      testCase "array intervals in constructor fields see con and var declarations" $ do
        let withField field = Text.unlines ["con N : Int", "{:", "  data P = C (" <> field <> ")", ":}"]
        _ <- convert (withField "array [0 .. N) of Int")
        result <- runConvert (withField "array [0 .. M) of Int")
        case result of
          Left (VarNotInScope name _) -> name @?= "M"
          other -> assertFailure ("expected VarNotInScope, got " ++ show other),
      -- {:
      --   k = 10
      --   data P = C (array [0 .. k) of Int)   -- 接受
      -- :}
      --
      -- Constructor field 在 {: :} 裡，和 value signature 一樣看得到 {: :} 的定義。
      testCase "array intervals in constructor fields see {: :} definitions" $ do
        _ <- convert (Text.unlines ["{:", "  k = 10", "  data P = C (array [0 .. k) of Int)", ":}"])
        pure (),
      -- con a : Int
      -- var x : Int
      -- x := a                       -- 接受
      -- a := 1                       -- 拒絕
      -- x, a := 1, 2                 -- 拒絕
      -- a := new (1)                 -- 拒絕
      -- a := *x                      -- 拒絕
      -- if True -> a := 1 fi         -- 拒絕
      -- do True -> a := 1 od         -- 拒絕
      --
      -- con 不能被 assign，alloc 和 lookup 也算 assign。
      -- guarded command 裡的 statement 也要檢查。
      -- Error 的 range 指向被 assign 的名字。
      testCase "statements cannot assign to a con" $ do
        let decls = ["con a : Int", "var x : Int"]
        _ <- convert (Text.unlines (decls ++ ["x := a"]))
        let rejects stmt = do
              result <- runConvert (Text.unlines (decls ++ [stmt]))
              case result of
                Left (AssignToConst name _) -> name @?= "a"
                other -> assertFailure (Text.unpack stmt ++ ": expected AssignToConst, got " ++ show other)
        mapM_
          rejects
          [ "a := 1",
            "x, a := 1, 2",
            "a := new (1)",
            "a := *x",
            "if True -> a := 1 fi",
            "do True -> a := 1 od"
          ]
        result <- runConvert (Text.unlines (decls ++ ["x, a := 1, 2"]))
        case result of
          Left (AssignToConst _ range) -> range @?= Just (mkRange (mkPos 3 4) (mkPos 3 5))
          other -> assertFailure ("expected AssignToConst, got " ++ show other),
      -- con a : array [0 .. 3) of Int
      -- var b : array [0 .. 3) of Int
      -- b[0] := a[0]                 -- 接受
      -- b := a                       -- 接受
      -- a[0] := 42                   -- 拒絕
      -- if True -> a[0] := 42 fi     -- 拒絕
      --
      -- Array 是值，a[0] := 42 的意思是 a := a[0 ↦ 42]，等於換掉整個 a，
      -- 所以 con array 的 element 也不能被 assign。
      -- Error 的 range 指向 array 的名字。
      testCase "con array elements cannot be assigned" $ do
        let decls = ["con a : array [0 .. 3) of Int", "var b : array [0 .. 3) of Int"]
        _ <- convert (Text.unlines (decls ++ ["b[0] := a[0]", "b := a"]))
        let rejects stmt column = do
              result <- runConvert (Text.unlines (decls ++ [stmt]))
              case result of
                Left (AssignToConst name range) -> do
                  name @?= "a"
                  range @?= Just (mkRange (mkPos 3 column) (mkPos 3 (column + 1)))
                other -> assertFailure (Text.unpack stmt ++ ": expected AssignToConst, got " ++ show other)
        rejects "a[0] := 42" 1
        rejects "if True -> a[0] := 42 fi" 12,
      -- var X, P : Int
      -- con N : Int
      -- X := 1         -- 接受
      -- P := new (1)   -- 接受
      -- X := *P        -- 接受
      -- N := 1         -- 拒絕
      --
      -- @SCM: "最早的設計中 con 是大寫，var 是小寫。後來我覺得不想要依賴這個限制。"
      -- 大小寫和 con／var 無關，所以大寫的 var 可以被 assign，
      -- 大寫的 con 要報 AssignToConst，而不是 parse error。
      testCase "uppercase names can be assigned unless they are cons" $ do
        let decls = ["var X, P : Int", "con N : Int"]
        _ <- convert (Text.unlines (decls ++ ["X := 1", "P := new (1)", "X := *P"]))
        result <- runConvert (Text.unlines (decls ++ ["N := 1"]))
        case result of
          Left (AssignToConst name _) -> name @?= "N"
          other -> assertFailure ("expected AssignToConst, got " ++ show other),
      -- {:
      --   data P = C
      -- :}
      -- C := 1   -- 拒絕
      --
      -- := 左邊可以是大寫之後，data constructor 也能寫在左邊，
      -- 但 constructor 不是 con／var，不能被 assign。
      testCase "data constructors cannot be assigned" $ do
        result <- runConvert (Text.unlines ["{:", "  data P = C", ":}", "C := 1"])
        case result of
          Left (SpecOnlyIdentifier name _) -> name @?= "C"
          other -> assertFailure ("expected SpecOnlyIdentifier, got " ++ show other)
    ]

prettyRoundTrip :: Text -> IO Text
prettyRoundTrip input = do
  program <- convert input
  let formatted = Text.pack (show (Pretty.pretty program))
  void (convert formatted)
  pure formatted

convert :: Text -> IO (A.Program ())
convert src = do
  result <- runConvert src
  case result of
    Left err -> assertFailure ("scope error: " ++ show err)
    Right prog -> return prog

runConvert :: Text -> IO (Either ScopeError (A.Program ()))
runConvert src = case Parser.scanAndParse Parser.program "<test>" src of
  Left err -> assertFailure ("parse error: " ++ show err)
  Right concrete ->
    return (runExcept (evalStateT (runReaderT (toAbstract concrete) emptyScopeEnv) 0))

lookupVal :: Text -> A.Program () -> IO (A.Expr ())
lookupVal name prog =
  case [e | (n, _, Just e) <- A.vals prog, nameToText n == name] of
    [e] -> return e
    es -> assertFailure ("expected one definition of " ++ show name ++ ", got " ++ show (length es))
