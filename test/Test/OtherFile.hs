{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Tests of highlighting that Agda sends for another file than the one it
-- loads (#73). Agda sends it from 2.9 on.
module Test.OtherFile (tests, runSessionWithOptionsIn, initializationOptions) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Text (Text)
import qualified Data.Text as Text
import Language.LSP.Test
import System.Directory (createDirectoryIfMissing)
import System.Environment (getEnvironment)
import System.FilePath (takeFileName, (</>))
import System.Process (CreateProcess (cwd, env))
import Test.Hover (copyTree)
import Test.LSP (runIOTCM, withTempDir)
import Test.Tasty
import Test.Tasty.HUnit

tests :: FilePath -> TestTree
tests alsPath =
  testGroup
    "Other-file highlighting"
#if MIN_VERSION_Agda(2,9,0)
    [ testCase "with the capability, other-file highlighting names its file" $ do
        responses <- loadMain alsPath "als-test-other-file-with" ["otherFileHighlighting"]
        highlightingTargets responses @?= ["Broken.agda"],
      testCase "without the capability, ALS drops other-file highlighting" $ do
        responses <- loadMain alsPath "als-test-other-file-without" []
        highlightingTargets responses @?= [],
      testCase "in raw mode without the capability, ALS drops other-file highlighting" $ do
        responses <- loadMain (alsPath ++ " --raw") "als-test-other-file-raw" []
        rawHighlightingTargets responses @?= []
    ]
#else
    []
#endif

-- | Loads Main.agda, whose import Broken.agda has a type error, with the
-- given server command, in a session whose client lists the given
-- capabilities. Returns the responses to the load.
loadMain :: String -> String -> [Text] -> IO [JSON.Value]
loadMain server name capabilities = withTempDir name $ \dir -> do
  copyTree ("test" </> "data" </> "OtherFile") dir
  let file = dir </> "Main.agda"
      load = "IOTCM " ++ show file ++ " NonInteractive Direct( Cmd_load " ++ show file ++ " [] )"
  runSessionWithOptionsIn server dir (initializationOptions capabilities) (runIOTCM load)

-- | The initialization options that agda-mode sends: its config, and the
-- capabilities it lists
initializationOptions :: [Text] -> JSON.Object
initializationOptions capabilities =
  KeyMap.fromList
    [ ("commandLineOptions", JSON.toJSON ([] :: [Text])),
      ("capabilities", JSON.toJSON capabilities)
    ]

-- | The file name of the target of each 'ResponseHighlightingInfoDirect'
-- that names one. Its contents are then the highlighting and the target.
highlightingTargets :: [JSON.Value] -> [FilePath]
highlightingTargets responses =
  [ takeFileName (Text.unpack target)
  | JSON.Object response <- responses,
    KeyMap.lookup "tag" response == Just "ResponseHighlightingInfoDirect",
    Just (JSON.Array contents) <- [KeyMap.lookup "contents" response],
    [_, JSON.String target] <- [toList contents]
  ]

-- | The file name of the target of each highlighting response in raw mode
-- that names one. Agda adds the "file" field only for a target.
rawHighlightingTargets :: [JSON.Value] -> [FilePath]
rawHighlightingTargets responses =
  [ takeFileName (Text.unpack target)
  | JSON.Object response <- responses,
    KeyMap.lookup "tag" response == Just "ResponseJSONRaw",
    Just (JSON.Object contents) <- [KeyMap.lookup "contents" response],
    KeyMap.lookup "kind" contents == Just "HighlightingInfo",
    Just (JSON.String target) <- [KeyMap.lookup "file" contents]
  ]

-- | Runs a session in the given directory, with an empty AGDA_DIR there, so
-- the user's libraries and defaults stay out. lsp-test sends the client
-- config as the initialization options of the initialize request.
runSessionWithOptionsIn :: String -> FilePath -> JSON.Object -> Session a -> IO a
runSessionWithOptionsIn server dir options session = do
  let agdaDir = dir </> ".agda"
  createDirectoryIfMissing True agdaDir
  environment <- filter ((/= "AGDA_DIR") . fst) <$> getEnvironment
  let inDir process = process {cwd = Just dir, env = Just (("AGDA_DIR", agdaDir) : environment)}
      sessionConfig = defaultConfig {lspConfig = options}
  runSessionWithConfigCustomProcess inDir sessionConfig server fullLatestClientCaps dir session
