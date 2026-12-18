{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}

module Pretty.AbstractLN where

import qualified Data.Text as Text
import Pretty.Common ()
import Prettyprinter
import Render.Element (Inlines, inlinesToDocWith)
import Render.Syntax.AbstractLN ()
import Render.Types
import qualified Render.Types as LN
import Syntax.AbstractLN
import Syntax.AbstractLN.Scope (openProgram)
import Syntax.Common.Types (Name)
import Syntax.Parser.Lexer (Tok (TokDispose))

fromRenderLN :: (LN.Render a) => a -> Doc ann
fromRenderLN = inlinesToDocLN . LN.render

fromRenderPrecLN :: (LN.Render a) => LN.PrecContext -> a -> Doc ann
fromRenderPrecLN ctx = inlinesToDocLN . LN.renderPrec ctx

inlinesToDocLN :: Inlines -> Doc ann
inlinesToDocLN =
  inlinesToDocWith
    (align . nest indentationWidth . sep)
    (align . concatWith (\a b -> a <> hardline <> b))

indentationWidth :: Int
indentationWidth = 4

indent' :: Doc ann -> Doc ann
indent' = indent indentationWidth

class PrettyPrec a where
  prettyPrec :: PrecContext -> a -> Doc ann

instance (PrettyPrec a, PrettyPrec b) => PrettyPrec (Either a b) where
  prettyPrec i (Left x) = prettyPrec i x
  prettyPrec i (Right x) = prettyPrec i x

-- | Program
instance Pretty (Program a) where
  pretty program =
    vsep
      [ "-- Consts",
        consts'',
        "-- Vars",
        vars'',
        "-- Definitions",
        "{:",
        indent' $
          vsep
            [ "-- Types",
              typs',
              "-- Constructors",
              ctors',
              "-- Vals",
              vals''
            ],
        ":}",
        "-- Properties",
        props'',
        "-- Program",
        prog'',
        "-- Pragma",
        pragma''
      ]
    where
      (typs, ctors, vals', consts', vars', props', prog', pragma') = openProgram [] program
      typs' = vsep $ map prettyType typs
      ctors' = vsep $ map prettyCtor ctors
      vals'' = concatWith (\a b -> a <> line <> line <> b) $ map prettyVal vals'
      consts'' = vsep $ map (("con" <+>) . prettyVar) consts'
      vars'' = vsep $ map (("var" <+>) . prettyVar) vars'
      props'' = vsep $ map pretty props'
      prog'' = vsep $ map pretty prog'
      pragma'' = vsep $ map pretty pragma'

      prettyType :: (Name, Int) -> Doc ann
      prettyType (tyName, arity) = "data" <+> pretty tyName <+> hsep (punctuate " " (map pretty (arityToPseudoParams arity)))

      prettyCtor :: (Name, Type) -> Doc ann
      prettyCtor (ctorName, typ) = pretty ctorName <+> ":" <+> pretty typ

      prettyVal :: (Name, Maybe Type, Maybe (Expr a)) -> Doc ann
      prettyVal (name, typ, expr) = case (typ, expr) of
        (Just typ', Just expr') -> vsep [prettySig typ', prettyDef expr']
        (Just typ', Nothing) -> prettySig typ'
        (Nothing, Just expr') -> prettyDef expr'
        (Nothing, Nothing) -> error "erroneous syntax given to render"
        where
          prettySig typ' = pretty name <+> ":" <+> pretty typ'
          prettyDef expr' = pretty name <+> "=" <+> pretty expr'

      prettyVar :: (Name, Type) -> Doc ann
      prettyVar (name, typ) = pretty name <+> ":" <+> pretty typ

      arityToPseudoParams arity =
        take arity $
          map Text.singleton ['a' .. 'z']
            ++ map (("t" <>) . Text.pack . show) [0 :: Int ..]

--------------------------------------------------------------------------------

-- | Stmt
instance Pretty (Stmt a) where
  pretty (Skip _) = "skip"
  pretty (Abort _) = "abort"
  pretty (Assign xs _) =
    hsep (punctuate "," (map (either pretty pretty) lhs))
      <+> ":="
      <+> hsep (punctuate "," (map pretty rhs))
    where
      (lhs, rhs) = unzip xs
  pretty (AAssign x i e _) =
    pretty x <> "[" <> pretty i <> "]" <> ":=" <> pretty e
  pretty (Assert p _) = "{ " <> pretty p <> " }"
  pretty (LoopInvariant p bnd _) =
    "{ " <> pretty p <> " , bnd: " <> pretty bnd <> " }"
  pretty (Do gdCmds _) = prettyGuarded "do" "od" gdCmds
  pretty (If gdCmds _) = prettyGuarded "if" "fi" gdCmds
  pretty (Spec content _) = "[!" <> pretty content <> "!]"
  -- pretty (Proof anchor contents _) =
  --   -- "{-" <> vsep (map (\x -> pretty x <> line) anchors) <> "-}"
  --   "{- #" <> pretty anchor <> line <> pretty contents <> line <> "-}"
  pretty (Alloc x es _) =
    pretty x
      <+> ":="
      <+> "new ("
      <+> hsep (punctuate ", " (map pretty es))
      <+> ")"
  pretty (HLookup x e _) = pretty x <+> ":=" <+> ("*" <> pretty e)
  pretty (HMutate e1 e2 _) = ("*" <> pretty e1) <+> ":=" <+> pretty e2
  pretty (Dispose e _) = pretty (show TokDispose) <+> pretty e

-- Put the first guard after the opening keyword and indent subsequent guards.
prettyGuarded :: Doc ann -> Doc ann -> [GdCmd a] -> Doc ann
prettyGuarded opening closing [] = align (vsep [opening, closing])
prettyGuarded opening closing (first : rest) =
  align . vsep $
    [opening <+> pretty first]
      ++ map (indent' . ("|" <+>) . pretty) rest
      ++ [closing]

instance Pretty (GdCmd a) where
  pretty (GdCmd guard body _) =
    case body of
      [] -> error "erroneous syntax given to render"
      -- If contains either single Do or If, make the stmt on the next line
      [Do {}] -> body'
      [If {}] -> body'
      -- If contains only 1 stmt, then keep it on the same line with gaurd
      [stmt] -> header <+> align (pretty stmt)
      -- Otherwise, make stmts on the net line to keep consistency
      _ -> body'
    where
      header = pretty guard <+> "->"
      body' = header <> hardline <> indent' (vsep (map pretty body))

-- | Literals
instance Pretty Lit where
  pretty = fromRenderLN

-- --------------------------------------------------------------------------------

-- | Expressions
instance Pretty (Expr a) where
  pretty = prettyPrec NoContext

instance PrettyPrec (Expr a) where
  prettyPrec = fromRenderPrecLN

instance Pretty (Pattern a) where
  pretty = prettyPrec NoContext

instance PrettyPrec (Pattern a) where
  prettyPrec = fromRenderPrecLN

-- | Kind
instance Pretty Var where
  pretty = fromRenderLN

instance Pretty (Hole a) where
  pretty = fromRenderLN

instance Pretty Pragma where
  pretty = fromRenderLN

-- | Type
instance Pretty Type where
  pretty = fromRenderLN
