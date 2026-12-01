{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests of the configuration that agda-mode sends
module Test.Config (tests) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Text (Text)
import Language.LSP.Protocol.Message
import Language.LSP.Test
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnvironment)
import System.FilePath ((</>))
import System.Process (CreateProcess (cwd, env))
import Test.Hover (copyTree)
import Test.LSP (runIOTCM, withTempDir)
import Test.Tasty
import Test.Tasty.HUnit

tests :: FilePath -> TestTree
tests alsPath =
  testGroup
    "Config"
    [ testCase "a load uses command-line options changed after startup" (optionsChangedAfterStartup alsPath)
    ]

-- | Loads a file that needs K, then turns on --without-K through a
-- configuration change, and loads it again. The second load fails only if
-- ALS uses the new options.
optionsChangedAfterStartup :: FilePath -> IO ()
optionsChangedAfterStartup alsPath = withTempDir "als-test-config" $ \dir -> do
  copyTree ("test" </> "data" </> "WithoutK") dir
  let file = dir </> "K.agda"
      load = "IOTCM " ++ show file ++ " NonInteractive Direct( Cmd_load " ++ show file ++ " [] )"
  (first, second) <- runSessionWithConfigIn alsPath dir (config []) $ do
    first <- displayInfoTags <$> runIOTCM load
    setConfig (config ["--without-K"])
    -- lsp-test answers this request itself, with the new config; the
    -- server applies the answer before it handles the next command
    waitForConfigurationRequest
    second <- displayInfoTags <$> runIOTCM load
    return (first, second)
  (first, second) @?= (["DisplayInfoAllGoalsWarnings"], ["DisplayInfoError"])

-- | Reads messages until the server sends a workspace/configuration request
waitForConfigurationRequest :: Session ()
waitForConfigurationRequest = do
  msg <- anyMessage
  case msg of
    FromServerMess SMethod_WorkspaceConfiguration _ -> return ()
    _ -> waitForConfigurationRequest

-- | The client config, with the server's "dummy" section
config :: [Text] -> JSON.Object
config options =
  KeyMap.fromList
    [("dummy", JSON.object ["commandLineOptions" JSON..= options])]

-- | The tag of the DisplayInfo in each 'ResponseDisplayInfo'
displayInfoTags :: [JSON.Value] -> [JSON.Value]
displayInfoTags responses =
  [ tag
  | JSON.Object response <- responses,
    KeyMap.lookup "tag" response == Just "ResponseDisplayInfo",
    Just (JSON.Object info) <- [KeyMap.lookup "contents" response],
    Just tag <- [KeyMap.lookup "tag" info]
  ]

-- | Runs a session in the given directory with the given client config, and
-- with an empty AGDA_DIR there, so the user's libraries and defaults stay
-- out. The test sees the server's workspace/configuration requests.
runSessionWithConfigIn :: FilePath -> FilePath -> JSON.Object -> Session a -> IO a
runSessionWithConfigIn alsPath dir clientConfig session = do
  let agdaDir = dir </> ".agda"
  createDirectoryIfMissing True agdaDir
  environment <- filter ((/= "AGDA_DIR") . fst) <$> getEnvironment
  let inDir process = process {cwd = Just dir, env = Just (("AGDA_DIR", agdaDir) : environment)}
      sessionConfig = defaultConfig {lspConfig = clientConfig, ignoreConfigurationRequests = False}
  runSessionWithConfigCustomProcess inDir sessionConfig alsPath fullLatestClientCaps dir session
