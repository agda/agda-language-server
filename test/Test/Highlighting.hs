{-# LANGUAGE OverloadedStrings #-}

-- | Tests of the highlighting that ALS sends through temporary files, when
-- the highlighting method is Indirect
module Test.Highlighting (tests) where

import Control.Monad.IO.Class (liftIO)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString as ByteString
import Data.Foldable (toList)
import qualified Data.Text as Text
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>))
import Test.LSP (runIOTCM, withTempDir)
import Test.OtherFile (initializationOptions, runSessionWithOptionsIn)
import Test.Tasty
import Test.Tasty.HUnit

tests :: FilePath -> TestTree
tests alsPath =
  testGroup
    "Highlighting"
    [ testCase "highlighting in temporary files equals direct highlighting" $
        withTempDir "als-test-highlighting" $ \dir -> do
          -- the message of the type error has both the non-ASCII path and "Set₁"
          let file = dir </> "né" </> "Broken.agda"
          createDirectoryIfMissing True (dir </> "né")
          writeFile file "module Broken where\n\nx : Set\nx = Set\n"
          direct <- highlightingAfterLoad alsPath dir file "Direct"
          indirect <- highlightingAfterLoad alsPath dir file "Indirect"
          indirect @?= direct
    ]

-- | Loads a file with the given highlighting method, in a session of its
-- own. Returns the highlighting that each response carries.
highlightingAfterLoad :: FilePath -> FilePath -> FilePath -> String -> IO [JSON.Value]
highlightingAfterLoad alsPath dir file method =
  runSessionWithOptionsIn alsPath dir (initializationOptions []) $ do
    responses <- runIOTCM ("IOTCM " ++ show file ++ " NonInteractive " ++ method ++ "( Cmd_load " ++ show file ++ " [] )")
    liftIO $ concat <$> mapM highlighting responses

-- | The highlighting in a response, or in the temporary file that it names,
-- which the client has to remove. Agda may choose Direct for a response even
-- when the method is Indirect.
highlighting :: JSON.Value -> IO [JSON.Value]
highlighting (JSON.Object response)
  | Just (JSON.Array contents) <- KeyMap.lookup "contents" response =
      case (KeyMap.lookup "tag" response, toList contents) of
        (Just "ResponseHighlightingInfoDirect", info : _) -> return [info]
        (Just "ResponseHighlightingInfoIndirect", JSON.String path : _) -> do
          let tempFile = Text.unpack path
          bytes <- ByteString.readFile tempFile
          removeFile tempFile
          either assertFailure (return . pure) (JSON.eitherDecodeStrict bytes)
        _ -> return []
highlighting _ = return []
