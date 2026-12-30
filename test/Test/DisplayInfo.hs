{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests of the texts that ALS sends for agda-mode to show in its panel
module Test.DisplayInfo (tests) where

import qualified Agda.IR as IR
import qualified Data.Aeson as JSON
import Data.List (intercalate)
import System.Directory (canonicalizePath)
import System.FilePath ((</>))
import Test.Constraints (genericBlocks, texts)
import Test.Hover (copyTree)
import Test.LSP (displayInfos, runIOTCM, withTempDir)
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
              ],
      testCase "a load lists its errors and warnings" $
        withTempDir "als-test-display-warnings" $ \dir -> do
          copyTree ("test" </> "data" </> "Warnings") dir
          let file = dir </> "Warnings.agda"
          responses <-
            runSessionWithOptionsIn alsPath dir (initializationOptions []) $
              runIOTCM ("IOTCM " ++ show file ++ " NonInteractive Direct( Cmd_load " ++ show file ++ " [] )")
          -- Agda prints the path with its symbolic links resolved
          printed <- canonicalizePath file
          displayInfos responses
            @?= [ JSON.toJSON . IR.ResponseDisplayInfo $
                    IR.DisplayInfoAllGoalsWarnings
                      "*All Errors, Warnings*"
                      []
                      []
                      [ intercalate
                          "\n"
                          [ unreachableClause printed,
                            "Unreachable clause",
                            "when checking the definition of g"
                          ]
                      ]
                      [ intercalate
                          "\n"
                          [ missingCase printed,
                            "Incomplete pattern matching for f. Missing cases:",
                            "  f b",
                            "when checking the definition of f"
                          ]
                      ]
                ]
    ]

-- | How the warning and the error of Warnings.agda start, given its path
unreachableClause, missingCase :: FilePath -> String
#if MIN_VERSION_Agda(2,8,0)
unreachableClause file = file ++ ":13.1-8: warning: -W[no]UnreachableClauses"
missingCase file = file ++ ":9.1-4: error: [CoverageIssue]"
#else
unreachableClause file = file ++ ":13,1-8\nwarning: -W[no]UnreachableClauses"
missingCase file = file ++ ":9,1-4"
#endif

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
