{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.Definition where

import Syntax.Common hiding (Fixity (..))
import Syntax.Concrete hiding (Op)
import Syntax.Parser.Basics
import Syntax.Parser.Expr
import Syntax.Parser.Token
import Syntax.Parser.Types
import Syntax.Parser.Util
import Text.Megaparsec hiding
  ( ParseError,
    Pos,
    State,
    Token,
    parse,
    tokens,
  )
import Prelude hiding
  ( EQ,
    GT,
    LT,
    Ordering,
    lookup,
  )

definition :: Parser Definition
definition = choice [try valDefnSig, typeDefn, valDefn]
  where
    valDefnSig :: Parser Definition
    valDefnSig = ValDefnSig <$> declBase identifier

    -- The parameters are atomic patterns, so @f Leaf x = 0@ has two parameters.
    valDefn :: Parser Definition
    valDefn = do
      (name, params) <- functionLhs
      ValDefn name params <$> tokenEQ <*> expression

    -- As in Haskell, the function and some of its parameters may be in
    -- parentheses: @(f x) y = …@.
    functionLhs :: Parser (Name, [Pattern])
    functionLhs = do
      (name, params) <-
        choice
          [ tokenParenOpen *> functionLhs <* tokenParenClose,
            (\name -> (name, [])) <$> identifier
          ]
      rest <- many atomicPattern
      return (name, params ++ rest)

    -- `data T a1 a2 ... = C1 ai1 ai2 .. | C2 ... | ...`
    typeDefn :: Parser Definition
    typeDefn = TypeDefn <$> tokenData <*> upper <*> many lower <*> tokenEQ <*> sepByGuardBar typeDefnCtor

    typeDefnCtor :: Parser TypeDefnCtor
    typeDefnCtor =
      TypeDefnCtor
        <$> upper
        <*> (maybe [] (reverse . unwindTApp) <$> optional type')
      where
        unwindTApp :: Type -> [Type]
        unwindTApp (TApp ts t) = t : unwindTApp ts
        unwindTApp t = [t]

    sepByGuardBar :: Parser a -> Parser (SepBy "|" a)
    sepByGuardBar = sepBy' tokenGuardBar

definitionBlock :: Parser DefinitionBlock
definitionBlock = DefinitionBlock <$> tokenDeclOpen <*> sepByAlignmentOrSemi definition <*> tokenDeclClose

-- `n : type`
declBase :: Parser Name -> Parser DeclBase
declBase name = DeclBase <$> sepByComma name <*> tokenColon <*> type'

-- `{ expr }`
declProp :: Parser DeclProp
declProp = DeclProp <$> tokenBraceOpen <*> expression <*> tokenBraceClose
