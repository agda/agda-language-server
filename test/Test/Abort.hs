{-# LANGUAGE OverloadedStrings #-}

-- | Tests of aborting a command with 'Cmd_abort', which agda-mode's Abort
-- command sends (banacorn/agda-mode-vscode#481)
module Test.Abort (tests) where

import qualified Agda.IR as IR
import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as JSON
import Language.LSP.Test (Session)
import System.FilePath ((</>))
import Test.Hover (copyTree)
import Test.LSP (collectResponses, displayInfos, runIOTCM, sendIOTCM, withTempDir)
import Test.OtherFile (initializationOptions, runSessionWithOptionsIn)
import Test.Tasty
import Test.Tasty.HUnit

tests :: FilePath -> TestTree
tests alsPath =
  testGroup
    "Abort"
    [ testCase "an abort interrupts the running command, and the next command works" $
        afterLoad alsPath "als-test-abort-running" $ \cmd -> do
          sendIOTCM (cmd slow)
          sendIOTCM (cmd "Cmd_abort")
          aborted <- collectResponses
          liftIO $
            aborted
              @?= [ JSON.toJSON IR.ResponseDoneAborting,
                    JSON.toJSON (IR.ResponseStatus False False False)
                  ]

          -- Agda loads the file again first, so there are other responses too
          next <- displayInfos <$> runIOTCM (cmd one)
          liftIO $ next @?= [normalForm "1"],
      testCase "an abort while nothing runs does nothing" $
        afterLoad alsPath "als-test-abort-idle" $ \cmd -> do
          sendIOTCM (cmd "Cmd_abort")
          responses <- runIOTCM (cmd one)
          liftIO $
            responses
              @?= [ JSON.toJSON (IR.ResponseStatus True False False),
                    normalForm "1"
                  ]
    ]
  where
    -- Takes about a second, then ends by itself, so a broken abort fails the
    -- test instead of hanging it
    slow = "Cmd_compute_toplevel DefaultCompute \"drain (exp 20)\""
    one = "Cmd_compute_toplevel DefaultCompute \"suc zero\""
    normalForm = JSON.toJSON . IR.ResponseDisplayInfo . IR.DisplayInfoNormalForm

-- | Loads Abort.agda in a fresh session, then runs the given session, which
-- gets the function that makes a command for that file
afterLoad :: FilePath -> String -> ((String -> String) -> Session a) -> IO a
afterLoad alsPath name session = withTempDir name $ \dir -> do
  copyTree ("test" </> "data" </> "Abort") dir
  let file = dir </> "Abort.agda"
      cmd c = "IOTCM " ++ show file ++ " NonInteractive Direct( " ++ c ++ " )"
  runSessionWithOptionsIn alsPath dir (initializationOptions []) $ do
    _ <- runIOTCM (cmd ("Cmd_load " ++ show file ++ " []"))
    session cmd
