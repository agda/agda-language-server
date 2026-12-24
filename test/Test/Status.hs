{-# LANGUAGE OverloadedStrings #-}

-- | Tests of the status that ALS sends, which agda-mode shows in its panel
-- header (banacorn/agda-mode-vscode#479)
module Test.Status (tests) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import System.FilePath ((</>))
import Test.Hover (copyTree)
import Test.LSP (runIOTCM, withTempDir)
import Test.OtherFile (initializationOptions, runSessionWithOptionsIn)
import Test.Tasty
import Test.Tasty.HUnit

tests :: FilePath -> TestTree
tests alsPath =
  testGroup
    "Status"
    [ testCase "the status tells which arguments are shown" $ do
        statuses <-
          statusesAfterLoad
            alsPath
            [ "ShowIrrelevantArgs True",
              "ShowImplicitArgs True",
              "ShowIrrelevantArgs False"
            ]
        -- checked, implicit arguments shown, irrelevant arguments shown
        statuses
          @?= [ [JSON.toJSON [False, False, True]],
                [JSON.toJSON [False, True, True]],
                [JSON.toJSON [False, True, False]]
              ]
    ]

-- | Loads a file with an open goal, which is therefore never fully checked,
-- then sends the commands in the same session. Returns the contents of each
-- 'ResponseStatus' that each command sends.
statusesAfterLoad :: FilePath -> [String] -> IO [[JSON.Value]]
statusesAfterLoad alsPath commands = withTempDir "als-test-status" $ \dir -> do
  copyTree ("test" </> "data" </> "NameKinds") dir
  let file = dir </> "NameKinds.agda"
      cmd c = "IOTCM " ++ show file ++ " NonInteractive Direct( " ++ c ++ " )"
  runSessionWithOptionsIn alsPath dir (initializationOptions []) $ do
    _ <- runIOTCM (cmd ("Cmd_load " ++ show file ++ " []"))
    mapM (fmap statusContents . runIOTCM . cmd) commands

-- | The contents of each 'ResponseStatus'
statusContents :: [JSON.Value] -> [JSON.Value]
statusContents responses =
  [ contents
  | JSON.Object response <- responses,
    KeyMap.lookup "tag" response == Just "ResponseStatus",
    Just contents <- [KeyMap.lookup "contents" response]
  ]
