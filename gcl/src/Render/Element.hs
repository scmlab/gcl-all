{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

module Render.Element
  ( Section (..),
    Block (..),
    Deco (..),
    isEmpty,
    -- , proofObligationE
    -- , specE
    Inlines (..),
    textE,
    codeE,
    linkE,
    redexE,
    parensE,
    iconE,
    horzE,
    vertE,
    -- combinators
    (<+>),
    punctuateAfterE,
    punctuateE,
    sepByCommaE,
    inlinesToDocWith,
    -- HTML rendering
    inlinesToHtml,
  )
where

import Data.Aeson (ToJSON (toJSON))
import Data.Foldable (toList)
import Data.Sequence (Seq (..))
import qualified Data.Sequence as Seq
import Data.String (IsString (..))
import Data.Text (Text)
import qualified Data.Text as Text
import GCL.Range
import GHC.Generics (Generic)
import Prettyprinter (Pretty (..))
import qualified Prettyprinter as Pretty

--------------------------------------------------------------------------------

-- | For decorating a block
data Deco = Plain | Red | Yellow | Blue | Green
  deriving (Eq, Generic)

instance ToJSON Deco

-- | Basic unit for representing something like a PO or a Spec
--   A Section is comprised of a series of Block elements
data Section = Section Deco [Block]
  deriving (Eq, Generic)

instance ToJSON Section

instance Pretty Section where
  pretty (Section _ blocks) = Pretty.vsep (map pretty blocks)

--------------------------------------------------------------------------------

-- | Block elements
data Block
  = -- Plain header with optional location
    Header Text (Maybe Range)
  | -- Special header for Proof Obligations
    HeaderWithButtons
      Text -- Header text
      (Maybe Range) -- Header location
      Text -- Anchor hash
      (Maybe Range) -- Anchor location
  | Paragraph Inlines
  | Code Inlines
  deriving (Eq, Generic)

-- Represent Block with String literals
instance IsString Block where
  fromString s = Paragraph (fromString s)

instance Pretty Block where
  pretty (Header header Nothing) = pretty header
  pretty (Header header (Just range)) = pretty header <> " at " <> pretty range
  pretty (HeaderWithButtons header Nothing hash Nothing) =
    pretty header <> " #" <> pretty hash
  pretty (HeaderWithButtons header Nothing hash (Just anchor)) =
    pretty header <> " #" <> pretty hash <> " anchored at " <> pretty anchor
  pretty (HeaderWithButtons header (Just range) hash Nothing) =
    pretty header <> " at " <> pretty range <> " #" <> pretty hash
  pretty (HeaderWithButtons header (Just range) hash (Just anchor)) =
    pretty header
      <> " at "
      <> pretty range
      <> " #"
      <> pretty hash
      <> " anchored at "
      <> pretty anchor
  pretty (Paragraph inlines) = pretty inlines
  pretty (Code inlines) = "`" <> pretty inlines <> "`"

instance ToJSON Block

--------------------------------------------------------------------------------

-- | Datatype for representing a consecutive series of inline elements
newtype Inlines = Inlines {unInlines :: Seq Inline}
  deriving (Eq, Ord)

-- Represent Inlines with String literals
instance IsString Inlines where
  fromString s = Inlines (Seq.singleton (Text (Text.pack s) mempty))

-- | You can join two Inlines using `(<>)`
instance Semigroup Inlines where
  Inlines as <> Inlines bs = Inlines (merge as bs)
    where
      merge :: Seq Inline -> Seq Inline -> Seq Inline
      merge Empty ys = ys
      merge (xs :|> x) ys = merge xs (cons x ys)

      cons :: Inline -> Seq Inline -> Seq Inline
      cons (Text s c) (Text t d :<| xs)
        | -- merge 2 adjacent Text if they have the same classnames
          c == d =
            Text (s <> t) c :<| xs
        | otherwise = Text s c :<| Text t d :<| xs
      cons (Text s c) (Horz [] :<| xs) = cons (Text s c) xs
      cons (Text s c) (Horz (Inlines t : ts) :<| xs) =
        -- merge Text with Horz when possible
        Horz (Inlines (cons (Text s c) t) : ts) :<| xs
      cons x xs = x :<| xs

instance Monoid Inlines where
  mempty = Inlines mempty

instance ToJSON Inlines where
  toJSON (Inlines xs) = toJSON xs

instance Pretty Inlines where
  pretty = inlinesToDocWith Pretty.sep Pretty.vcat

-- | Convert inlines with caller-supplied layouts for horizontal and vertical groups.
inlinesToDocWith ::
  ([Pretty.Doc ann] -> Pretty.Doc ann) ->
  ([Pretty.Doc ann] -> Pretty.Doc ann) ->
  Inlines ->
  Pretty.Doc ann
inlinesToDocWith horizontal vertical =
  Pretty.hcat . map (inlineToDocWith horizontal vertical) . insertSpaces . toList . unInlines

-- | insert space before and after inline code snippets
insertSpaces :: [Inline] -> [Inline]
insertSpaces xs =
  xs >>= \case
    Snpt x -> [Text " " [], Snpt x, Text " " []]
    others -> [others]

instance Show Inlines where
  show = show . pretty

-- | To see if the rendered text is "empty"
isEmpty :: Inlines -> Bool
isEmpty inlines = all elemIsEmpty (Seq.viewl (unInlines inlines))
  where
    elemIsEmpty :: Inline -> Bool
    elemIsEmpty (Icon _ _) = False
    elemIsEmpty (Text "" _) = True
    elemIsEmpty (Snpt xs) = isEmpty xs
    elemIsEmpty (Text _ _) = False
    elemIsEmpty (Link _ xs _) = all elemIsEmpty $ unInlines xs
    elemIsEmpty (Redex _ xs) = all elemIsEmpty $ unInlines xs
    elemIsEmpty (Horz xs) = all isEmpty xs
    elemIsEmpty (Vert xs) = all isEmpty xs
    elemIsEmpty (Parn _) = False
    elemIsEmpty (PrHz _) = False

infixr 6 <+>

-- | Like `<>` but with a space in between
(<+>) :: Inlines -> Inlines -> Inlines
x <+> y
  | isEmpty x = y
  | isEmpty y = x
  | otherwise = x <> " " <> y

textE :: Text -> Inlines
textE s = Inlines $ Seq.singleton $ Text s mempty

-- | Mark a piece of inline elements as inline code
codeE :: Inlines -> Inlines
codeE xs = Inlines $ Seq.singleton $ Snpt xs

-- | Text with source location
linkE :: Range -> Inlines -> Inlines
linkE range xs = Inlines $ Seq.singleton $ Link range xs []

-- | Mark a piece of inline elements as a redex, carrying its path
redexE :: [Int] -> Inlines -> Inlines
redexE path xs = Inlines $ Seq.singleton $ Redex path xs

-- | Note: when there's only 1 Horz inside a Parn, convert it to PrHz
parensE :: Inlines -> Inlines
parensE (Inlines (Horz xs :<| Empty)) = Inlines $ Seq.singleton $ PrHz xs
parensE others = Inlines $ Seq.singleton $ Parn others

iconE :: String -> Inlines
iconE s = Inlines $ Seq.singleton $ Icon s []

-- | Horizontal listing
horzE :: [Inlines] -> Inlines
horzE = Inlines . pure . Horz

-- | Vertical listing
vertE :: [Inlines] -> Inlines
vertE = Inlines . pure . Vert

punctuateAfterE :: Inlines -> [Inlines] -> [Inlines]
punctuateAfterE _ [] = []
punctuateAfterE delim xs =
  zipWith (<>) xs (replicate (length xs - 1) delim ++ [mempty])

punctuateE :: Inlines -> [Inlines] -> Inlines
punctuateE delim = horzE . punctuateAfterE delim

sepByCommaE :: [Inlines] -> Inlines
sepByCommaE = punctuateE ","

--------------------------------------------------------------------------------

type ClassNames = [String]

-- | Internal type, to be converted to JSON values
data Inline
  = Icon String ClassNames
  | Text Text ClassNames
  | -- | "Snippet" for inline code
    Snpt Inlines
  | Link Range Inlines ClassNames
  | -- | A redex node, carrying its path (to be emitted as data-redex)
    Redex [Int] Inlines
  | -- | Horizontal grouping, wrap when there's no space
    Horz [Inlines]
  | -- | Vertical grouping, each children would end with a newline
    Vert [Inlines]
  | -- | Parenthese
    Parn Inlines
  | -- | Parenthese around a Horizontal, special case
    PrHz [Inlines]
  deriving (Eq, Ord, Generic)

instance ToJSON Inline

instance Show Inline where
  show = show . pretty

instance Pretty Inline where
  pretty = inlineToDocWith Pretty.sep Pretty.vcat

inlineToDocWith ::
  ([Pretty.Doc ann] -> Pretty.Doc ann) ->
  ([Pretty.Doc ann] -> Pretty.Doc ann) ->
  Inline ->
  Pretty.Doc ann
inlineToDocWith horizontal vertical inline = case inline of
  Icon _ _ -> mempty
  Text s _ -> pretty s
  Snpt xs -> convert xs
  Link _ xs _ -> convert xs
  Redex _ xs -> convert xs
  Horz xs -> horizontal (map convert xs)
  Vert xs -> vertical (map convert xs)
  Parn x -> "(" <> convert x <> ")"
  PrHz xs -> "(" <> Pretty.hcat (map convert xs) <> ")"
  where
    convert = inlinesToDocWith horizontal vertical

--------------------------------------------------------------------------------
-- HTML rendering
--
-- Render Inlines to an HTML fragment. Layout follows the `Pretty Inlines`
-- instance (top-level: concat, since `<+>` already inserts spaces as Text;
-- Horz: space-separated like `sep`). `Redex` nodes become
-- <span class="gcl-redex" data-redex="0,1">...</span>.

inlinesToHtml :: Inlines -> Text
inlinesToHtml = Text.concat . map inlineToHtml . insertSpaces . toList . unInlines

inlineToHtml :: Inline -> Text
inlineToHtml (Icon _ _) = ""
inlineToHtml (Text s _) = escapeHtml s
inlineToHtml (Snpt xs) = inlinesToHtml xs
inlineToHtml (Link _ xs _) = inlinesToHtml xs
inlineToHtml (Horz xs) = Text.intercalate " " (map inlinesToHtml xs)
inlineToHtml (Vert xs) = Text.intercalate "\n" (map inlinesToHtml xs)
inlineToHtml (Parn x) = "(" <> inlinesToHtml x <> ")"
inlineToHtml (PrHz xs) = "(" <> Text.concat (map inlinesToHtml xs) <> ")"
inlineToHtml (Redex path xs) =
  "<span class=\"gcl-redex\" data-redex=\""
    <> pathToText path
    <> "\">"
    <> inlinesToHtml xs
    <> "</span>"

pathToText :: [Int] -> Text
pathToText = Text.intercalate "," . map (Text.pack . show)

escapeHtml :: Text -> Text
escapeHtml = Text.concatMap esc
  where
    esc '&' = "&amp;"
    esc '<' = "&lt;"
    esc '>' = "&gt;"
    esc '"' = "&quot;"
    esc '\'' = "&#39;"
    esc c = Text.singleton c
