{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Render.Class
  ( Render (..),
    -- RenderTCM (..),
    renderM,
    renderP,
    renderA,
    renderATop,
  )
where

import Agda.Syntax.Fixity (Precedence (TopCtx))
import qualified Agda.Syntax.Translation.AbstractToConcrete as A
import qualified Agda.TypeChecking.Monad.Base as A
import Agda.TypeChecking.Monad.State (getScope)
import Agda.Utils.List1 (List1)
import Agda.Utils.List2 (List2)
import           Agda.Syntax.Common.Pretty (Doc)
import qualified Agda.Syntax.Common.Pretty as Doc

import Data.Int (Int32)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word32)
import GHC.Exts (IsList (toList))
import Render.NameKinds (FixKinds (..), Heads, printedKinds)
import Render.RichText

--------------------------------------------------------------------------------

-- | Typeclass for rendering Inlines
class Render a where
  render :: a -> Inlines
  renderPrec :: Int -> a -> Inlines
  -- | Like Agda's 'prettyList': how a list of this type is rendered
  renderList :: [a] -> Inlines

  render = renderPrec 0
  renderPrec = const render
  renderList xs = "[" <> fsep (punctuate "," (fmap render xs)) <> "]"

-- | Rendering undersome context
-- class RenderTCM a where
--   renderTCM :: a -> Agda.TCM Inlines

-- | Simply "pure . render"
renderM :: (Applicative m, Render a) => a -> m Inlines
renderM = pure . render

-- | Render instances of Pretty
renderP :: (Applicative m, Doc.Pretty a) => a -> m Inlines
renderP = pure . text . Doc.render . Doc.pretty

-- | like 'prettyA', with the names' real kinds ('fixKinds')
renderA :: (Render c, FixKinds c, Heads a, A.ToConcrete a, A.ConOfAbs a ~ c) => a -> A.TCM Inlines
renderA x = do
  kinds <- printedKinds x
  c <- A.abstractToConcrete_ x
  scope <- getScope
  pure (render (fixKinds scope kinds c))

-- | like 'prettyATop', with the names' real kinds ('fixKinds')
renderATop :: (Render c, FixKinds c, Heads a, A.ToConcrete a, A.ConOfAbs a ~ c) => a -> A.TCM Inlines
renderATop x = do
  kinds <- printedKinds x
  c <- A.abstractToConcreteCtx TopCtx x
  scope <- getScope
  pure (render (fixKinds scope kinds c))

--------------------------------------------------------------------------------

-- | Other instances of Render
instance Render Int where
  render = text . show

instance Render Int32 where
  render = text . show

instance Render Word32 where
  render = text . show

instance Render Integer where
  render = text . show

instance Render Bool where
  render = text . show

instance Render Text where
  render = text . Text.unpack

instance Render Doc where
  render = text . Doc.render

instance (Render a) => Render (Maybe a) where
  renderPrec p Nothing = mempty
  renderPrec p (Just x) = renderPrec p x

instance (Render a) => Render [a] where
  render = renderList

instance (Render a) => Render (List1 a) where
  render = render . toList

instance (Render a) => Render (List2 a) where
  render = render . toList
