{-# LANGUAGE OverloadedStrings #-}

module Timebox.Daemon (runDaemon) where

import Control.Concurrent (forkIO, myThreadId, threadDelay, throwTo)
import Control.Concurrent.MVar (MVar, modifyMVar, newMVar, takeMVar)
import Control.Exception (IOException, catch, displayException, finally, throwIO)
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Utf8
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)
import System.Directory (createDirectoryIfMissing, removeFile, renameFile)
import System.Exit (ExitCode (ExitSuccess), die)
import System.FilePath ((<.>), (</>))
import System.IO (stderr)
import System.IO.Error (isDoesNotExistError)
import System.Posix.Signals (Handler (CatchOnce), installHandler, sigTERM)
import System.Process (callProcess)
import Timebox.Daemon.Core (BoxId, Daemon, StartResult (..), StopResult (..), Tick (..), idle, start, stop, tick)
import Timebox.Duration (renderDuration)
import Timebox.Protocol (ErrorReason (..), Request (..), Response (..), parseRequest, renderResponse)
import Timebox.Socket (isListening, serve, socketPath)
import Timebox.StateFile (renderState)
import Timebox.Task (Task, taskText)

soundFile :: FilePath
soundFile = "/usr/share/sounds/freedesktop/stereo/complete.oga"

runDaemon :: FilePath -> IO ()
runDaemon runtimeDir = do
  let socket = socketPath runtimeDir
      stateDir = runtimeDir </> "timebox"
      stateFile = stateDir </> "current"
  createDirectoryIfMissing False stateDir
  listening <- isListening socket
  when listening $ die "timebox daemon is already running"
  removeIfExists socket
  removeIfExists stateFile
  daemon <- newMVar idle
  mainThread <- myThreadId
  void (installHandler sigTERM (CatchOnce (throwTo mainThread ExitSuccess)) Nothing)
  serve socket (logLine ("Listening on " <> Text.pack socket)) (respond stateFile daemon)
    `finally` shutDown daemon [stateFile, socket]

-- | Take the lock for good, so no request or timer can write the state file
-- again, then remove what this daemon created.
shutDown :: MVar Daemon -> [FilePath] -> IO ()
shutDown daemon files = do
  void (takeMVar daemon)
  mapM_ removeIfExists files

respond :: FilePath -> MVar Daemon -> ByteString -> IO ByteString
respond stateFile daemon line = renderResponse <$> case parseRequest line of
  Nothing -> pure (Err InvalidRequest)
  Just (StartRequest duration task) -> do
    now <- getPOSIXTime
    result <- transition daemon (start now duration task) $ \outcome -> case outcome of
      Started _ deadline -> writeState stateFile deadline task
      AlreadyRunning _ -> pure ()
    case result of
      Started box _ -> do
        logLine ("Box started: " <> taskText task <> " (" <> renderDuration duration <> ")")
        Ok <$ forkIO (watch stateFile daemon box task)
      AlreadyRunning running -> pure (Busy running)
  Just StopRequest -> do
    result <- transition daemon stop $ \outcome -> case outcome of
      StoppedBox _ -> removeIfExists stateFile
      NothingRunning -> pure ()
    case result of
      StoppedBox stopped -> do
        logLine ("Box stopped: " <> taskText stopped)
        pure (Stopped stopped)
      NothingRunning -> pure Idle

watch :: FilePath -> MVar Daemon -> BoxId -> Task -> IO ()
watch stateFile daemon box task = do
  threadDelay 1_000_000
  now <- getPOSIXTime
  result <- transition daemon (tick box now) $ \outcome ->
    when (outcome == TimeUp) (removeIfExists stateFile)
  case result of
    StillRunning -> watch stateFile daemon box task
    TimeUp -> do
      logLine ("Time is up: " <> taskText task)
      playSound
    Gone -> pure ()

-- | Run one step of the daemon core and its file change under the lock, so
-- the state file always matches the state, whatever order requests arrive in.
transition :: MVar Daemon -> (Daemon -> (a, Daemon)) -> (a -> IO ()) -> IO a
transition daemon step effect = modifyMVar daemon $ \state -> do
  let (result, next) = step state
  effect result
  pure (next, result)

writeState :: FilePath -> POSIXTime -> Task -> IO ()
writeState stateFile deadline task = do
  let temporary = stateFile <.> "tmp"
  ByteString.writeFile temporary (renderState deadline task)
  renameFile temporary stateFile

removeIfExists :: FilePath -> IO ()
removeIfExists path =
  removeFile path `catch` \e -> unless (isDoesNotExistError e) (throwIO e)

playSound :: IO ()
playSound =
  callProcess "pw-play" [soundFile] `catch` \e ->
    logLine ("Could not play the sound: " <> Text.pack (displayException (e :: IOException)))

-- | Log to stderr, which is unbuffered, so each line reaches the journal at
-- once. Written as UTF-8 whatever the locale, since tasks can be any text.
logLine :: Text -> IO ()
logLine message = Utf8.hPutStr stderr (message <> "\n")
