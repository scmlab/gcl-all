{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Syntax.Parser.Program where

import Data.List (foldl')
import qualified Data.Text as Text
import GCL.Range (R (..))
import Syntax.Common.Types (Name)
import qualified Syntax.Concrete.Types as C
import Syntax.Parser.Basics
import Syntax.Parser.Definition
import Syntax.Parser.Lexer (Tok (..))
import Syntax.Parser.Stmt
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

--------------------------------------------------------------------------------
-- Program
--------------------------------------------------------------------------------

data Construct
  = Definition C.DefinitionBlock
  | Declaration C.Declaration
  | Statement C.Stmt
  | Pragma C.Pragma
  | Proof C.ProofLit

program :: Parser C.Program
program = do
  mixed <-
    sepByAlignmentOrSemi
      ( choice
          [ Declaration <$> declaration <?> "declaration",
            Definition <$> definitionBlock <?> "definition block",
            Statement <$> statement program,
            Pragma <$> blockComment <?> "block comment",
            Proof <$> proofLit <?> "proof literal"
          ]
      )

  let (defns, decls, stmts, pragmas, proofs) =
        foldl'
          ( \(defns', decls', stmts', pragmas', proofs') c ->
              case c of
                Definition defn -> (defn : defns', decls', stmts', pragmas', proofs')
                Declaration decl -> (defns', decl : decls', stmts', pragmas', proofs')
                Statement stmt -> (defns', decls', stmt : stmts', pragmas', proofs')
                Pragma pragma -> (defns', decls', stmts', pragma : pragmas', proofs')
                Proof proof -> (defns', decls', stmts', pragmas', proof : proofs')
          )
          ([], [], [], [], [])
          (reverse mixed)

  return $ C.Program defns decls stmts pragmas proofs

--------------------------------------------------------------------------------
-- Declaration
--------------------------------------------------------------------------------

declaration :: Parser C.Declaration
declaration = choice [constDecl, varDecl] <?> "declaration"

constDecl :: Parser C.Declaration
constDecl = C.ConstDecl <$> tokenConst <*> declType identifier

varDecl :: Parser C.Declaration
varDecl = C.VarDecl <$> tokenVar <*> declType identifier

-- `n : type` | `n : type { expr }`
declType :: Parser Name -> Parser C.DeclType
declType name = C.DeclType <$> declBase name <*> optional declProp

blockComment :: Parser C.Pragma
blockComment =
  C.Pragma
    <$> tokenPragmaOpen
    <*> try proofBlock
    <*> tokenPragmaClose

proofBlock :: Parser C.PragmaContent
proofBlock = C.Proof <$> proof <*> tokenProofSep <*> proofText
  where
    proof = takeWhileP (Just "proof") notTokProofSep

    notTokProofSep (R _ TokProofSep) = False
    notTokProofSep _ = True

    proofText = takeWhileP (Just "proof text") notTokPragmaClose

notTokPragmaClose :: R Tok -> Bool
notTokPragmaClose (R _ TokPragmaClose) = False
notTokPragmaClose _ = True

proofLit :: Parser C.ProofLit
proofLit = do
  (contents, range) <- getRange $ extract tokProof
  let (proof, suffix) = Text.breakOn "---" contents
  case Text.stripPrefix "---" suffix of
    Just proofText -> return $ C.ProofLit (Text.strip proof) (Text.strip proofText) range
    Nothing -> fail "expected proof separator ---"
  where
    tokProof (TokProof contents) = Just contents
    tokProof _ = Nothing
