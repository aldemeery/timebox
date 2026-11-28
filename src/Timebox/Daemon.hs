{-# LANGUAGE OverloadedStrings #-}

module Timebox.Daemon (runDaemon) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, stateTVar)
import Control.Exception (IOException, catch, displayException, throwIO)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Utf8
import Data.Time.Clock.POSIX (getPOSIXTime)
import System.Directory (removeFile)
import System.Exit (die)
import System.IO (stderr)
import System.IO.Error (isDoesNotExistError)
import System.Process (callProcess)
import Timebox.Daemon.Core (BoxId, Daemon, StartResult (..), StopResult (..), Tick (..), idle, start, stop, tick)
import Timebox.Duration (renderDuration)
import Timebox.Protocol (ErrorReason (..), Request (..), Response (..), parseRequest, renderResponse)
import Timebox.Socket (isListening, serve)
import Timebox.Task (Task, taskText)

soundFile :: FilePath
soundFile = "/usr/share/sounds/freedesktop/stereo/complete.oga"

runDaemon :: FilePath -> IO ()
runDaemon path = do
  listening <- isListening path
  when listening $ die "timebox daemon is already running"
  removeFile path `catch` \e -> if isDoesNotExistError e then pure () else throwIO e
  daemon <- newTVarIO idle
  serve path (logLine ("Listening on " <> Text.pack path)) (respond daemon)

respond :: TVar Daemon -> ByteString -> IO ByteString
respond daemon line = renderResponse <$> case parseRequest line of
  Nothing -> pure (Err InvalidRequest)
  Just (StartRequest duration task) -> do
    now <- getPOSIXTime
    result <- atomically (stateTVar daemon (start now duration task))
    case result of
      Started box -> do
        logLine ("Box started: " <> taskText task <> " (" <> renderDuration duration <> ")")
        Ok <$ forkIO (watch daemon box task)
      AlreadyRunning running -> pure (Busy running)
  Just StopRequest -> do
    result <- atomically (stateTVar daemon stop)
    case result of
      StoppedBox stopped -> do
        logLine ("Box stopped: " <> taskText stopped)
        pure (Stopped stopped)
      NothingRunning -> pure Idle

watch :: TVar Daemon -> BoxId -> Task -> IO ()
watch daemon box task = do
  threadDelay 1_000_000
  now <- getPOSIXTime
  result <- atomically (stateTVar daemon (tick box now))
  case result of
    StillRunning -> watch daemon box task
    TimeUp -> do
      logLine ("Time is up: " <> taskText task)
      playSound
    Gone -> pure ()

playSound :: IO ()
playSound =
  callProcess "pw-play" [soundFile] `catch` \e ->
    logLine ("Could not play the sound: " <> Text.pack (displayException (e :: IOException)))

-- | Log to stderr, which is unbuffered, so each line reaches the journal at
-- once. Written as UTF-8 whatever the locale, since tasks can be any text.
logLine :: Text -> IO ()
logLine message = Utf8.hPutStr stderr (message <> "\n")
