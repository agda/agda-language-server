-- | Rendering tests: ALS's renderer must print what Agda's printer prints,
-- checked on the fixed collection of trees in "Test.Render.Cases".
module Test.Render (tests) where

import Test.Tasty
import qualified Test.Render.Trees as Trees

tests :: TestTree
tests = testGroup "Render" [Trees.tests, Trees.labels]
