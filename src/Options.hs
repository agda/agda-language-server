{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}

module Options
  ( Options (..),
    getOptionsFromArgv,
    versionNumber,
    versionString,
    usageMessage,
    Config (..),
    initConfig,
    Capabilities (..),
    parseCapabilities,
  )
where

import Data.Aeson.Types hiding
  ( Options,
    defaultOptions,
  )
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Version (versionBranch)
import GHC.Generics (Generic)
import qualified Paths_agda_language_server as Paths
import System.Console.GetOpt
import System.Environment (getArgs)
import Text.Read (readMaybe)

getOptionsFromArgv :: IO Options
getOptionsFromArgv = do
  -- extract options for Agda from ARGV
  (argvForALS, argvForAgda) <- extractAgdaOpts <$> getArgs
  -- parse options for ALS
  (opts, _) <- parseOpts argvForALS
  -- save options for Agda back
  return $ opts {optRawAgdaOptions = argvForAgda}

usageMessage :: String
usageMessage = usageInfo usage options ++ usageAboutAgdaOptions

--------------------------------------------------------------------------------

-- | Command-line arguments
data Options = Options
  { optViaTCP :: Maybe Int,
    optRawAgdaOptions :: [String],
    optRawResponses :: Bool,
    -- | Load the file again for every hover, without the hover cache
    optNoHoverCache :: Bool,
    optSetup :: Bool,
    optHelp :: Bool,
    optVersion :: Bool
  }

defaultOptions :: Options
defaultOptions =
  Options {optViaTCP = Nothing, optRawAgdaOptions = [], optRawResponses = False, optNoHoverCache = False, optSetup = False, optHelp = False, optVersion = False}

options :: [OptDescr (Options -> Options)]
options =
  [ Option
      ['h']
      ["help"]
      (NoArg (\opts -> opts {optHelp = True}))
      "print this help message",
    Option
      ['p']
      ["port"]
      ( OptArg
          ( \port opts -> case port of
              Just n -> opts {optViaTCP = readMaybe n}
              Nothing -> opts {optViaTCP = Just 4096}
          )
          "PORT"
      )
      "talk with the editor via TCP port (4096 as default)",
    Option
      []
      ["raw"]
      (NoArg (\opts -> opts {optRawResponses = True}))
      "return all responses in raw JSON format",
    Option
      []
      ["no-hover-cache"]
      (NoArg (\opts -> opts {optNoHoverCache = True}))
      "load the file again for every hover, for comparison with the hover cache",
#if MIN_VERSION_Agda(2,8,0)
    Option
      []
      ["setup"]
      (NoArg (\opts -> opts {optSetup = True}))
      "run Agda setup and exit",
#endif
    Option
      ['V']
      ["version"]
      (NoArg (\opts -> opts {optVersion = True}))
      "print version information and exit"
  ]

-- | Defaults to 0 if the version number cannot be parsed from the package version.
versionNumber :: Int
versionNumber = fromMaybe 0 (listToMaybe (versionBranch Paths.version))

versionString :: String
versionString =
#if MIN_VERSION_Agda(2,9,0)
  "Agda v2.9.0 Language Server v" <> show versionNumber <> suffix
#elif MIN_VERSION_Agda(2,8,0)
  "Agda v2.8.0 Language Server v" <> show versionNumber <> suffix
#else
  "Agda v2.7.0.1 Language Server v" <> show versionNumber <> suffix
#endif
  where
#ifdef wasm32_HOST_ARCH
    suffix = " (WebAssembly build)"
#else
    suffix = ""
#endif

usage :: String
usage = versionString <> "\nUsage: als [Options...]\n"

usageAboutAgdaOptions :: String
usageAboutAgdaOptions = "\n  +AGDA [Options for Agda ...] -AGDA\n    To pass command line options to Agda, put them in between '+AGDA' and '-AGDA'\n    For example:\n      als -p=3000 +AGDA --cubical -AGDA\n    If you are using agda-mode on VS Code, put them in the Settings at:\n      agdaMode.connection.commandLineOptions\n"

parseOpts :: [String] -> IO (Options, [String])
parseOpts argv = case getOpt Permute options argv of
  (o, n, []) -> return (foldl (flip id) defaultOptions o, n)
  (_, _, errs) -> ioError $ userError $ concat errs ++ usageInfo usage options

-- | Removes RTS options from a list of options (stolen from Agda)
stripRTS :: [String] -> [String]
stripRTS [] = []
stripRTS ("--RTS" : argv) = argv
stripRTS (arg : argv)
  | is "+RTS" arg = stripRTS $ drop 1 $ dropWhile (not . is "-RTS") argv
  | otherwise = arg : stripRTS argv
  where
    is x arg = [x] == take 1 (words arg)

-- | Extract Agda options (+AGDA ... -AGDA) from a list of options
--
-- >>> extractAgdaOpts [ "als1", "+AGDA", "agda1", "-AGDA", "als2", "+AGDA", "agda2" ]
-- (["als1","als2"],["agda1","agda2"])
extractAgdaOpts :: [String] -> ([String], [String])
extractAgdaOpts argv = go False argv
  where
    go False ("+AGDA":xs) = go True xs
    go True ("-AGDA":xs) = go False xs
    go inagda (arg:xs) =
      let (forALS, forAgda) = go inagda xs in
      if inagda
        then (forALS, arg:forAgda)
        else (arg:forALS, forAgda)
    go _ [] = ([], [])

--------------------------------------------------------------------------------

newtype Config = Config {configRawAgdaOptions :: [String]}
  deriving (Eq, Show, Generic)

instance FromJSON Config where
  parseJSON (Object v) = Config <$> v .: "commandLineOptions"
  -- We do not expect a non-Object value here.
  -- We could use empty to fail, but typeMismatch
  -- gives a much more informative error message.
  parseJSON invalid =
    prependFailure "parsing Config failed, " (typeMismatch "Object" invalid)

initConfig :: Config
initConfig = Config []

--------------------------------------------------------------------------------

-- | The capabilities that agda-mode lists in the initialization options of
-- the initialize request. They tell ALS which responses agda-mode can handle.
newtype Capabilities = Capabilities
  { -- | Highlighting that Agda sends for another file than the current one
    capOtherFileHighlighting :: Bool
  }
  deriving (Eq, Show)

-- | Reads the list of names in the "capabilities" field. A missing field, or
-- one of another shape, lists no capability. Unknown names are ignored.
parseCapabilities :: Maybe Value -> Capabilities
parseCapabilities options =
  Capabilities {capOtherFileHighlighting = "otherFileHighlighting" `elem` names}
  where
    names :: [String]
    names = fromMaybe [] $ do
      Object object <- options
      parseMaybe (\o -> fromMaybe [] <$> o .:? "capabilities") object
