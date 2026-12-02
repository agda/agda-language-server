{-# OPTIONS_GHC -Wno-missing-methods #-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveGeneric #-}

module Agda
  ( start
  , runAgda
  , sendCommand
  , getCommandLineOptions
  , parseAgdaOptions
  , CommandReq(..)
  , CommandRes(..)
  ) where

import           Prelude                        hiding ( null )

import           Agda.Compiler.Backend          ( Backend, parseBackendOptions )
import           Agda.Compiler.Builtin          ( builtinBackends )
import           Agda.Convert                   ( fromResponse )
#if MIN_VERSION_Agda(2,9,0)
import           Agda.Interaction.Response      ( Response_boot
                                                  ( Resp_HighlightingInfo
                                                  )
                                                )
#endif
import           Agda.Interaction.Base          ( Command
                                                , Command'(Command, Done, Error)
                                                , CommandState(optionsOnReload)
                                                , IOTCM
                                                , initCommandState
                                                , parseIOTCM
                                                )

#if MIN_VERSION_Agda(2,8,0)
import           Agda.Interaction.Command       ( CommandM )
#endif
import           Agda.Syntax.Common.Pretty      ( render, vcat )
import           Agda.Interaction.InteractionTop
                                                ( initialiseCommandQueue
                                                , maybeAbort
                                                , runInteraction
#if MIN_VERSION_Agda(2,8,0)
#else
                                                , CommandM
#endif
                                                )
import           Agda.Interaction.Options       ( CommandLineOptions
                                                  ( optAbsoluteIncludePaths
                                                  )
                                                , defaultOptions
                                                , runOptM
                                                )
import           Agda.TypeChecking.Errors       ( getAllWarningsOfTCErr
                                                , prettyError
                                                , prettyTCWarnings'
                                                )
import           Agda.TypeChecking.Monad        ( HasOptions
                                                , MonadTCState
                                                , TCErr
                                                , commandLineOptions
                                                , runTCMTop'
#if MIN_VERSION_Agda(2,9,0)
                                                , ModifySession
                                                , lensBackends
                                                , setSession
#else
                                                , setTCLens
                                                , stBackends
#endif
                                                )
import           Agda.TypeChecking.Monad.Base   ( TCM )
import qualified Agda.TypeChecking.Monad.Benchmark
                                               as Bench
import           Agda.TypeChecking.Monad.State  ( setInteractionOutputCallback )
import           Agda.Utils.FileName            ( absolute )
import           Agda.Utils.Impossible          ( CatchImpossible
                                                  ( catchImpossible
                                                  )
                                                , Impossible
                                                )
import           Agda.Utils.Null                ( null )
import           Agda.VersionCommit             ( versionWithCommitInfo )
import           Control.Exception              ( SomeException
                                                , catch
                                                )
import           Control.Monad
import           Control.Monad.Except
import           Control.Monad.Reader
import           Control.Monad.State
import           Data.Aeson                     ( FromJSON
                                                , ToJSON(toJSON)
                                                , Value
                                                , fromJSON
                                                )
import qualified Data.Aeson                    as JSON
import           Data.IORef                     ( readIORef )
import           Data.Maybe                     ( listToMaybe )
import           Data.Text                      ( pack )
import           GHC.Generics                   ( Generic )
import           Monad
import           Options                        ( Capabilities(capOtherFileHighlighting)
                                                , Config(configRawAgdaOptions)
                                                , Options(optRawAgdaOptions, optRawResponses)
                                                , versionNumber
                                                )

import qualified Agda.IR                       as IR
import           Agda.Interaction.JSON          ( encode, encodeTCM )
import           Agda.Interaction.JSONTop       ()

getAgdaVersion :: String
getAgdaVersion = versionWithCommitInfo

start :: ServerM IO ()
start = do
  env <- ask

  writeLog "[Agda] interaction start"

  result <- runAgda $ do
    -- decides how to output Response
    lift $ setInteractionOutputCallback $ \response -> do
#if MIN_VERSION_Agda(2,9,0)
      -- highlighting for another file: it is sent only to an agda-mode that
      -- lists the otherFileHighlighting capability, in raw mode too. Any
      -- other agda-mode would apply it to the current file, so it is dropped
      -- instead.
      let forOtherFile = case response of
            Resp_HighlightingInfo _ _ _ _ (Just _) -> True
            _ -> False
#else
      let forOtherFile = False
#endif
      let raw = optRawResponses (envOptions env)
          canHandle = capOtherFileHighlighting (envCapabilities env)
      unless (forOtherFile && not canHandle) $ do
        resp <- if raw
          then do
            value <- (pure . encodeTCM) response
            resp' <- fmap IR.ResponseJSONRaw value
            return resp'
          else fromResponse response

        sendResponse env resp

    -- keep reading command
    commands <- liftIO $ initialiseCommandQueue (readCommand env)

    -- get command line options
    options  <- getCommandLineOptions

    -- start the loop
    let commandState = (initCommandState commands)
          { optionsOnReload = options { optAbsoluteIncludePaths = [] }
          }

    _ <- mapReaderT (`runStateT` commandState) (loop env)

    return ()
  -- TODO: we should examine the result
  case result of
    Left  _err -> return ()
    Right _val -> return ()
 where
  loop :: Env -> ServerM CommandM ()
  loop env = do
    Bench.reset
    done <- Bench.billTo [] $ do
      -- Agda calls this only after it reads the next command, so the
      -- options are the latest config when the command starts
      r <- lift $ maybeAbort $ \iotcm -> do
        runServerM env refreshOptions
        runInteraction iotcm
      case r of
        Done    -> return True -- Done.
        Error s -> do
          writeLog ("Error " <> pack s)
          return False
        Command _ -> do
          writeLog "[Response] Finished sending, waiting for them to complete"
          waitUntilResponsesSent
          signalCommandFinish
          return False

    lift Bench.print
    unless done (loop env)

  -- Takes the latest options, which may have changed since the last command
  refreshOptions :: ServerM CommandM ()
  refreshOptions = do
    options <- getCommandLineOptions
    lift $ modify $ \s -> s { optionsOnReload = options { optAbsoluteIncludePaths = [] } }

  -- Reads the next command from the Channel
  readCommand :: Env -> IO Command
  readCommand env = Command <$> consumeCommand env

--------------------------------------------------------------------------------

-- | Convert "CommandReq" to "CommandRes"

sendCommand :: MonadIO m => Value -> ServerM m Value
sendCommand value = do
    -- JSON Value => Request => Response
  case fromJSON value of
    JSON.Error msg ->
      return
        $  toJSON
        $  CmdRes
        $  Just
        $  CmdErrCannotDecodeJSON
        $  show msg
        ++ "\n"
        ++ show value
    JSON.Success request -> toJSON <$> handleCommandReq request


handleCommandReq :: MonadIO m => CommandReq -> ServerM m CommandRes
handleCommandReq CmdReqSYN    = return $ CmdResACK Agda.getAgdaVersion versionNumber
handleCommandReq (CmdReq cmd) = do
  case parseIOTCM cmd of
    Left err -> do
      writeLog $ "[Error] CmdErrCannotParseCommand:\n" <> pack err
      return $ CmdRes (Just (CmdErrCannotParseCommand err))
    Right iotcm -> do
      writeLog $ "[Request] " <> pack (show cmd)
      provideCommand iotcm
      return $ CmdRes Nothing

--------------------------------------------------------------------------------

getCommandLineOptions
#if MIN_VERSION_Agda(2,9,0)
  :: (HasOptions m, MonadTCState m, ModifySession m, MonadIO m)
  => ServerM m CommandLineOptions
#else
  :: (HasOptions m, MonadTCState m, MonadIO m) => ServerM m CommandLineOptions
#endif
getCommandLineOptions = do
  parsed <- parseAgdaOptions
  case parsed of
    -- something bad happened, use the default options instead,
    -- and register the backends with their default options
    Nothing          -> do
      forM_ (parseAgdaArgs []) $ \(bs, _) -> register bs
      commandLineOptions
    Just (bs, opts) -> do
      register bs
      return opts
 where
  -- every fresh TCM state starts with no backends
#if MIN_VERSION_Agda(2,9,0)
  register bs = lift $ setSession lensBackends bs
#else
  register bs = lift $ setTCLens stBackends bs
#endif

-- | The Agda options from ARGV and from agda-mode, with the backends they
-- set up, or Nothing if they do not parse
parseAgdaOptions :: MonadIO m => ServerM m (Maybe ([Backend], CommandLineOptions))
parseAgdaOptions = do
  -- command line options from ARGV
  argv   <- asks (optRawAgdaOptions . envOptions)
  -- command line options from agda-mode
  config <- configRawAgdaOptions <$> (liftIO . readIORef =<< asks envConfig)
  -- concatenate both
  return $ parseAgdaArgs (argv <> config)

parseAgdaArgs :: [String] -> Maybe ([Backend], CommandLineOptions)
parseAgdaArgs args = either (const Nothing) Just $
  fst $ runOptM $ parseBackendOptions builtinBackends args defaultOptions

-- | Run a TCM action in IO and throw away all of the errors
-- TODO: handle the caught errors
runAgda :: MonadIO m => ServerM TCM a -> ServerM m (Either String a)
runAgda p = do
  env <- ask
  let p' = runServerM env p
  liftIO
    $       runTCMTop'
              (                 (Right <$> p')
              `catchError`      handleTCErr
              `catchImpossible` handleImpossible
              )
    `catch` catchException
 where
  handleTCErr :: TCErr -> TCM (Either String a)
  handleTCErr err = do
    s2s <- prettyTCWarnings' =<< getAllWarningsOfTCErr err
    s1  <- prettyError err
    let ss       = filter (not . null) $ s2s ++ [s1]
    let errorMsg = render $ vcat ss
    return (Left errorMsg)

  handleImpossible :: Impossible -> TCM (Either String a)
  handleImpossible = return . Left . show

  catchException :: SomeException -> IO (Either String a)
  catchException e = return $ Left $ show e

--------------------------------------------------------------------------------

data CommandReq
  = CmdReqSYN -- ^ For client to initiate a 2-way handshake
  | CmdReq String
  deriving (Generic)

instance ToJSON CommandReq
instance FromJSON CommandReq

data CommandRes
  = CmdResACK -- ^ For server to complete a 2-way handshake
      String   -- ^ Version number of Agda
      Int -- ^ Version number of the language server
  | CmdRes -- ^ Response for 'CmdReq'
      (Maybe CommandErr) -- ^ 'Nothing' to indicate success
  deriving (Generic)

instance ToJSON CommandRes

data CommandErr
  = CmdErrCannotDecodeJSON String
  | CmdErrCannotParseCommand String
  deriving (Generic)

instance ToJSON CommandErr
