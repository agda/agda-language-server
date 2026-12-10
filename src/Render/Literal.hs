module Render.Literal where

import Agda.Syntax.Literal (Literal (..), showChar', showText)
import Agda.Utils.Float (toStringWithoutDotZero)
import Render.Class
import Render.Common ()
import Render.Name ()
import Render.RichText

--------------------------------------------------------------------------------

-- | Literal
instance Render Literal where
  render (LitNat n) = hlNumber $ text $ show n
  render (LitWord64 n) = hlNumber $ text $ show n
  render (LitFloat d) = hlNumber $ text $ toStringWithoutDotZero d
  render (LitString s) = hlString $ text $ showText s ""
  render (LitChar c) = hlString $ text $ "'" ++ showChar' c "'"
  render (LitQName x) = render x
  render (LitMeta _ x) = render x