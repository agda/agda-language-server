-- | Checks ALS's renderer against Agda's printer on the fixed collection of
-- trees in "Test.Render.Cases": the plain text of ALS's 'render' must be
-- Agda's 'prettyShow' of the same tree, up to whitespace, and it must carry
-- the highlighting labels that Agda's printer puts on the same text.
module Test.Render.Trees (tests, labels) where

import Test.Tasty
import Agda.Interaction.Highlighting.Common (toAtoms)
import Agda.Syntax.Common.Pretty (Pretty, Span (..), pretty, prettyShow, renderSpans)
import Data.Aeson (Value, parseJSON, toJSON, withObject, (.:))
import Data.Aeson.Types (Parser, listParser, parseEither)
import Data.Char (isSpace)
import Data.List (intercalate, stripPrefix)
import Data.Maybe (mapMaybe)
import Render.Class (render)
import Render.RichText (toPlainText)
import Test.Render.Cases (Case (..), cases)
import Test.Tasty.HUnit

tests :: TestTree
tests = testGroup "collected trees" (map check cases)

-- | The plain text of ALS's rendering of the tree is Agda's text for it, up
-- to whitespace
check :: Case -> TestTree
check (Case name _ tree) =
  testCase name $
    normalize (toPlainText (render tree)) @?= normalize (prettyShow tree)
  where
    normalize = unwords . words

labels :: TestTree
labels = testGroup "collected trees: labels" (map checkLabels cases)

-- | Every character of ALS's rendering of the tree, whitespace aside, has the
-- labels that Agda's printer gives it
checkLabels :: Case -> TestTree
checkLabels (Case name _ tree) =
  testCase name $
    fmap normalize (parseEither inlines (toJSON (render tree)))
      @?= Right (normalize (agdaLabelled tree))
  where
    normalize xs = [(c, filter (`notElem` ignored) ls) | (c, ls) <- xs, not (isSpace c)]

-- | The labels that are not compared
ignored :: [String]
ignored = ["symbol", "keyword", "number", "string", "pragma"]

-- | A text, each character with its labels
type Labelled = [(Char, [String])]

-- | The text Agda prints for the tree
agdaLabelled :: (Pretty a) => a -> Labelled
agdaLabelled tree = zipWith label [0 ..] str
  where
    (str, spans) = renderSpans (pretty tree)
    label i c = (c, concat [toAtoms a | Span start len a <- spans, start <= i, i < start + len])

-- | The text of 'toPlainText', read from the JSON that clients receive. The
-- labels are the @agda-aspect-*@ classes.
inlines :: Value -> Parser Labelled
inlines = fmap concat . listParser inline
  where
    inline = withObject "Inline" $ \o -> do
      tag <- o .: "tag"
      contents <- o .: "contents"
      case tag :: String of
        "Icon" -> classed <$> parseJSON contents
        "Text" -> classed <$> parseJSON contents
        "Link" -> do
          (_, xs, _) <- parseJSON contents :: Parser (Value, Value, Value)
          inlines xs
        "Hole" -> (\i -> plain ("?" ++ show (i :: Int))) <$> parseJSON contents
        "Horz" -> spaced contents
        "Vert" -> spaced contents
        "Parn" -> parenthesized <$> inlines contents
        "PrHz" -> parenthesized <$> spaced contents
        _ -> fail ("unknown inline: " ++ tag)

    classed (s, classes) = [(c, mapMaybe (stripPrefix "agda-aspect-") classes) | c <- s]
    plain s = classed (s, [])
    spaced = fmap (intercalate (plain " ")) . listParser inlines
    parenthesized x = plain "(" ++ x ++ plain ")"
