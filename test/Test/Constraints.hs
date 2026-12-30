{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Constraints that are blocked on a meta must name it as Agda does, not by
-- its internal name, which carries the hash of its module.
module Test.Constraints (tests, genericBlocks, texts) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Foldable (toList)
import Data.List (intercalate)
import qualified Data.Text as Text
import System.FilePath ((</>))
import Test.Hover (copyTree)
import Test.LSP (runIOTCM, withTempDir)
import Test.OtherFile (initializationOptions, runSessionWithOptionsIn)
import Test.Render.Trees (inlines)
import Test.Tasty
import Test.Tasty.HUnit

tests :: FilePath -> TestTree
tests alsPath =
  testGroup
    "Constraints"
    [ testCase "Show Constraints names metas as Agda does" $ do
        responses <- afterLoad alsPath "als-test-constraints-show" showConstraints
        fmap texts (genericBlocks responses)
          @?= [ ( intercalate
                    "\n"
                    [ "add (_8 (h = h)) (?0 (h = h)) = 2 : Nat",
                      "  (blocked on _8, belongs to problem 20)",
                      "_10 := λ h → refl (blocked on problem 20)"
                    ],
                  Nothing
                )
              ],
      testCase "goal constraints name metas as Agda does" $ do
        responses <- afterLoad alsPath "als-test-constraints-goal" "Cmd_goal_type_context Simplified 0 noRange \"\""
        fmap texts (constraintsSection (genericBlocks responses))
          @?= [ ( "add (_8 (h = h)) (?0 (h = h)) = 2 : Nat (blocked on _8, belongs to problem 20)",
                  Just "add (_8 (h = h)) (?0 (h = h)) = 2 : Nat\n  (blocked on _8, belongs to problem 20)"
                ),
                ( "_10 := λ h → refl (blocked on problem 20)",
                  Just "_10 := λ h → refl (blocked on problem 20)"
                )
              ]
    ]

-- | The command behind Show Constraints
showConstraints :: String
#if MIN_VERSION_Agda(2,9,0)
showConstraints = "Cmd_constraints AsIs"
#else
showConstraints = "Cmd_constraints"
#endif

-- | Loads BlockedOnMeta.agda in a fresh session, then sends the command.
-- Returns the responses to the command.
afterLoad :: FilePath -> String -> String -> IO [JSON.Value]
afterLoad alsPath name command = withTempDir name $ \dir -> do
  copyTree ("test" </> "data" </> "Constraints") dir
  let file = dir </> "BlockedOnMeta.agda"
      cmd c = "IOTCM " ++ show file ++ " NonInteractive Direct( " ++ c ++ " )"
  runSessionWithOptionsIn alsPath dir (initializationOptions []) $ do
    _ <- runIOTCM (cmd ("Cmd_load " ++ show file ++ " []"))
    runIOTCM (cmd command)

-- | The blocks of each 'DisplayInfoGeneric'
genericBlocks :: [JSON.Value] -> [JSON.Value]
genericBlocks responses =
  [ block
  | JSON.Object response <- responses,
    KeyMap.lookup "tag" response == Just "ResponseDisplayInfo",
    Just (JSON.Object info) <- [KeyMap.lookup "contents" response],
    KeyMap.lookup "tag" info == Just "DisplayInfoGeneric",
    Just (JSON.Array contents) <- [KeyMap.lookup "contents" info],
    [_, JSON.Array blocks] <- [toList contents],
    block <- toList blocks
  ]

-- | The blocks after the header "Constraints", the last section of a goal
constraintsSection :: [JSON.Value] -> [JSON.Value]
constraintsSection = drop 1 . dropWhile (not . isHeader)
  where
    isHeader (JSON.Object o) =
      KeyMap.lookup "tag" o == Just "Header"
        && KeyMap.lookup "contents" o == Just "Constraints"
    isHeader _ = False

-- | The rendered text of an 'Unlabeled' block, and its raw text if it has one
texts :: JSON.Value -> (String, Maybe String)
texts block = case block of
  JSON.Object o
    | KeyMap.lookup "tag" o == Just "Unlabeled",
      Just (JSON.Array fields) <- KeyMap.lookup "contents" o,
      (rendered : raw : _) <- toList fields ->
        (map fst (either error id (parseEither inlines rendered)), rawText raw)
  _ -> error ("not an Unlabeled block: " ++ show block)
  where
    rawText (JSON.String s) = Just (Text.unpack s)
    rawText _ = Nothing
