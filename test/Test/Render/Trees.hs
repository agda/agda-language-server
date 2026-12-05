{-# LANGUAGE CPP #-}

-- | Checks ALS's renderer against Agda's printer on the fixed collection of
-- trees in "Test.Render.Cases": the plain text of ALS's 'render' must be
-- Agda's 'prettyShow' of the same tree, up to whitespace.
module Test.Render.Trees (tests) where

import Test.Tasty

#if MIN_VERSION_Agda(2,9,0)
import Agda.Syntax.Common.Pretty (prettyShow)
import Render.Class (render)
import Render.RichText (toPlainText)
import Test.Render.Cases (Case (..), cases)
import Test.Tasty.HUnit
#endif

tests :: TestTree
#if MIN_VERSION_Agda(2,9,0)
tests = testGroup "collected trees" (map check cases)

-- | The plain text of ALS's rendering of the tree is Agda's text for it, up
-- to whitespace
check :: Case -> TestTree
check (Case name _ tree) =
  testCase name $
    normalize (toPlainText (render tree)) @?= normalize (prettyShow tree)
  where
    normalize = unwords . words
#else
tests = testGroup "collected trees" []
#endif
