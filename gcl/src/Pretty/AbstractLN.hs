{-# LANGUAGE FlexibleInstances #-}

module Pretty.AbstractLN where

import GCL.Range
import Pretty.Common ()
import Pretty.Util (DocWithRange)
import Prettyprinter
import Render.Syntax.AbstractLN ()
import Render.Types
import qualified Render.Types as LN
import Syntax.AbstractLN

fromRenderLN :: (LN.Render a) => a -> Doc ann
fromRenderLN x = pretty (LN.render x)

fromRenderPrecLN :: (LN.Render a) => LN.PrecContext -> a -> Doc ann
fromRenderPrecLN n x = pretty (LN.renderPrec n x)

class PrettyPrec a where
  prettyPrec :: PrecContext -> a -> Doc ann

class PrettyWithRange a where
  prettyWithRange :: a -> DocWithRange ann

instance (PrettyWithRange a, PrettyWithRange b) => PrettyWithRange (Either a b) where
  prettyWithRange (Left x) = prettyWithRange x
  prettyWithRange (Right x) = prettyWithRange x

instance (PrettyPrec a, PrettyPrec b) => PrettyPrec (Either a b) where
  prettyPrec i (Left x) = prettyPrec i x
  prettyPrec i (Right x) = prettyPrec i x

instance (PrettyWithRange a) => PrettyWithRange [a] where
  prettyWithRange = mconcat . map prettyWithRange

-- | Literals
instance Pretty Lit where
  pretty = fromRenderLN

-- --------------------------------------------------------------------------------

-- -- | Expressions
instance Pretty Expr where
  pretty = prettyPrec NoContext

instance PrettyPrec Expr where
  prettyPrec = fromRenderPrecLN

instance Pretty Pattern where
  pretty = prettyPrec NoContext

instance PrettyPrec Pattern where
  prettyPrec = fromRenderPrecLN
