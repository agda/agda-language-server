{-# LANGUAGE CPP #-}
{-# LANGUAGE ViewPatterns #-}

-- | Rendering tests (#73).
--
-- Each test loads a fixture in ALS, sends Agda the commands recorded for
-- it, and checks one property of every item that ALS sends both rendered
-- and as Agda's raw text: the plain text of the rendered item is Agda's
-- text, up to whitespace. The layout is the client's job; the text must
-- match.
module Test.Render (tests) where

import Test.Tasty

#if MIN_VERSION_Agda(2,9,0)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import qualified Data.Text as Text
import System.FilePath (dropExtension, (</>))
import Test.Hover (copyTree, runSessionIn)
import Test.LSP (runIOTCM, withTempDir)
import Test.Tasty.HUnit
import qualified Test.Render.Trees as Trees
#endif

tests :: FilePath -> TestTree
#if MIN_VERSION_Agda(2,9,0)
tests alsPath = testGroup "Render" (Trees.tests : map (sessionCase alsPath) fixtures)

-- | The fixtures under test/data/Render/fixtures that the real-session
-- tests load, each with its commands in test/data/Render/commands
fixtures :: [FilePath]
fixtures =
  [ "LaterPrims.agda",
    "Issue3072.agda",
    "SharedDefinitions.agda",
    "Issue5989/Import.agda",
    "Issue857.agda",
    "Issue4570.agda",
    "Issue2726.agda",
    "Issue2640.agda",
    "Issue4881a.agda",
    "Issue2368.agda",
    "LockInteractionPoint.agda",
    "Issue2028-where.agda",
    "Issue3069.agda",
    "Issue4949.agda",
    "Postpone.agda",
    "RewriteBinders.agda",
    "Issue7807.agda",
    "InstanceMeta.agda",
    "Issue1353.agda",
    "Issue1365.agda",
    "Issue7777.agda",
    "Issue8808.agda",
    "Extra.agda",
    "Modal.agda",
    "Issue501.agda",
    "Issue921.agda"
  ]

-- | Loads the fixture in ALS, sends its commands, and checks that the plain
-- text of every rendered item is Agda's raw text for it, up to whitespace.
-- The load must not fail, or nothing would be checked. Later commands may
-- fail: some name things that are not in scope, and render nothing.
sessionCase :: FilePath -> FilePath -> TestTree
sessionCase alsPath fixture = testCase fixture $ do
  commands <-
    JSON.eitherDecodeFileStrict ("test" </> "data" </> "Render" </> "commands" </> dropExtension fixture ++ ".json")
      >>= either (assertFailure . ("bad commands file: " ++)) return
  withTempDir ("als-test-render-" ++ map slash fixture) $ \dir -> do
    copyTree ("test" </> "data" </> "Render" </> "fixtures") dir
    let file = dir </> fixture
        iotcm cmd = "IOTCM " ++ show file ++ " NonInteractive Direct( " ++ cmd ++ " )"
        load = "Cmd_load " ++ show file ++ " [\"--no-libraries\", \"-i\", " ++ show dir ++ "]"
    (loaded, answers) <- runSessionIn alsPath dir $ do
      loaded <- runIOTCM (iotcm load)
      answers <- mapM (runIOTCM . iotcm) (commands :: [String])
      return (loaded, concat answers)
    errors loaded @?= []
    let items = concatMap renderedItems (loaded ++ answers)
    map (normalize . fst) items @?= map (normalize . snd) items
  where
    slash '/' = '-'
    slash c = c
    normalize = unwords . words

-- | The errors in 'ResponseDisplayInfo' responses
errors :: [JSON.Value] -> [String]
errors responses =
  [ Text.unpack e
  | Just info <- map displayInfo responses,
    Just (JSON.String e) <- [field "DisplayInfoError" info]
  ]

-- | The plain text and the raw text of every item that has both, in the
-- 'ResponseDisplayInfo' responses
renderedItems :: JSON.Value -> [(String, String)]
renderedItems response = case displayInfo response of
  Nothing -> []
  Just info ->
    concat
      [ [ item
        | Just (JSON.Array (toList -> [_, JSON.Array blocks])) <- [field "DisplayInfoGeneric" info],
          Just item <- map block (toList blocks)
        ],
        [ item
        | Just (JSON.Array (toList -> [_, JSON.Array goals, JSON.Array metas, _, _])) <- [field "DisplayInfoAllGoalsWarnings" info],
          Just item <- map block (toList goals ++ toList metas)
        ],
        [ item
        | tag <- ["DisplayInfoCurrentGoal", "DisplayInfoInferredType"],
          Just b <- [field tag info],
          Just item <- [block b]
        ]
      ]
  where
    block b = case (tagOf b, contentsOf b) of
      (Just "Labeled", Just (JSON.Array (toList -> (inlines : JSON.String raw : _)))) -> Just (plainText inlines, Text.unpack raw)
      (Just "Unlabeled", Just (JSON.Array (toList -> (inlines : JSON.String raw : _)))) -> Just (plainText inlines, Text.unpack raw)
      _ -> Nothing

-- | The 'IR.DisplayInfo' of a 'ResponseDisplayInfo' response
displayInfo :: JSON.Value -> Maybe JSON.Value
displayInfo response
  | tagOf response == Just "ResponseDisplayInfo" = contentsOf response
  | otherwise = Nothing

-- | The contents of a value with the given constructor tag
field :: Text.Text -> JSON.Value -> Maybe JSON.Value
field tag v
  | tagOf v == Just tag = contentsOf v
  | otherwise = Nothing

tagOf :: JSON.Value -> Maybe Text.Text
tagOf (JSON.Object o) | Just (JSON.String t) <- KeyMap.lookup "tag" o = Just t
tagOf _ = Nothing

contentsOf :: JSON.Value -> Maybe JSON.Value
contentsOf (JSON.Object o) = KeyMap.lookup "contents" o
contentsOf _ = Nothing

-- | 'Render.RichText.toPlainText' over the JSON of 'Inlines'
plainText :: JSON.Value -> String
plainText (JSON.Array xs) = concatMap inline (toList xs)
  where
    inline x = case (tagOf x, contentsOf x) of
      (Just "Icon", Just (JSON.Array (toList -> (JSON.String s : _)))) -> Text.unpack s
      (Just "Text", Just (JSON.Array (toList -> (JSON.String s : _)))) -> Text.unpack s
      (Just "Link", Just (JSON.Array (toList -> [_, ys, _]))) -> plainText ys
      (Just "Hole", Just (JSON.Number i)) -> "?" ++ show (round i :: Integer)
      (Just "Horz", Just (JSON.Array ys)) -> unwords (map plainText (toList ys))
      (Just "Vert", Just (JSON.Array ys)) -> unlines (map plainText (toList ys))
      (Just "Parn", Just ys) -> "(" ++ plainText ys ++ ")"
      (Just "PrHz", Just (JSON.Array ys)) -> "(" ++ unwords (map plainText (toList ys)) ++ ")"
      _ -> error ("not an inline: " ++ show x)
plainText v = error ("not inlines: " ++ show v)
#else
tests _ = testGroup "Render" []
#endif
