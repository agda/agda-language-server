{-# LANGUAGE OverloadedStrings #-}

-- | Tests of the texts that ALS sends for agda-mode to show in its panel
module Test.DisplayInfo (tests) where

import qualified Data.Aeson as JSON
import Data.List (intercalate)
import System.FilePath ((</>))
import Test.Constraints (genericBlocks, texts)
import Test.Hover (copyTree)
import Test.LSP (runIOTCM, withTempDir)
import Test.OtherFile (initializationOptions, runSessionWithOptionsIn)
import Test.Tasty
import Test.Tasty.HUnit

tests :: FilePath -> TestTree
tests alsPath =
  testGroup
    "Display info"
    [ testCase "Show Context lists each entry with its marks" $ do
        responses <- afterLoad alsPath "als-test-display-context" "Context" "Context.agda" "Cmd_context Simplified 0 noRange \"\""
        fmap texts (genericBlocks responses)
          @?= [ ( intercalate
                    "\n"
                    [ "e      : Nat   (erased)",
                      "@♭ c   : Nat",
                      "i      : Nat   (irrelevant)",
                      "p      : Point   (not in scope, instance)",
                      "n = n₁ : Nat   (not in scope)",
                      "n      : Nat",
                      "m      : Nat",
                      "m      = suc n"
                    ],
                  Nothing
                )
              ],
      testCase "the context of a goal lists each entry with its marks" $ do
        responses <- afterLoad alsPath "als-test-display-goal" "Context" "Context.agda" "Cmd_goal_type_context Simplified 0 noRange \"\""
        -- the first block is the type of the goal
        fmap texts (drop 1 (genericBlocks responses))
          @?= [ (text, Just text)
              | text <-
                  [ "m = suc n",
                    "m : Nat",
                    "n : Nat",
                    "n = n₁ : Nat   (not in scope)",
                    "p : Point   (not in scope, instance)",
                    "i : Nat   (irrelevant)",
                    "@♭ c : Nat",
                    "e : Nat   (erased)"
                  ]
              ]
    ]

-- | Loads the file from that directory of test/data in a fresh session, then
-- sends the command. Returns the responses to the command.
afterLoad :: FilePath -> String -> FilePath -> FilePath -> String -> IO [JSON.Value]
afterLoad alsPath name fixtures fixture command = withTempDir name $ \dir -> do
  copyTree ("test" </> "data" </> fixtures) dir
  let file = dir </> fixture
      cmd c = "IOTCM " ++ show file ++ " NonInteractive Direct( " ++ c ++ " )"
  runSessionWithOptionsIn alsPath dir (initializationOptions []) $ do
    _ <- runIOTCM (cmd ("Cmd_load " ++ show file ++ " []"))
    runIOTCM (cmd command)
