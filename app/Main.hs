{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Exception (throwIO, try)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO.Utf8 qualified as Utf8
import Data.Version (showVersion)
import PackageInfo_timebox (version)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, stderr, stdout)
import System.Posix.Env.ByteString (getArgs)
import Timebox.Args (Command (..), parseArgs)
import Timebox.Client (Outcome (..), connectionFailure, startOutcome, stopOutcome, unexpectedReply)
import Timebox.Daemon (runDaemon)
import Timebox.Protocol (Request (..), Response, parseResponse, renderRequest)
import Timebox.Socket (request, socketPath)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Nothing -> usageError
    Just Help -> writeStdout usage
    Just Version -> writeStdout ("timebox " <> Text.pack (showVersion version) <> "\n")
    Just (Start duration task) -> withRuntimeDir $ \dir ->
      askDaemon dir (StartRequest duration task) (startOutcome duration task)
    Just Stop -> withRuntimeDir $ \dir -> askDaemon dir StopRequest stopOutcome
    Just Daemon -> withRuntimeDir runDaemon

askDaemon :: FilePath -> Request -> (Response -> Outcome) -> IO ()
askDaemon dir message outcomeOf = do
  result <- try (request (socketPath dir) (renderRequest message))
  case result of
    Left e -> maybe (throwIO e) report (connectionFailure e)
    Right reply -> report (maybe unexpectedReply outcomeOf (parseResponse reply))

withRuntimeDir :: (FilePath -> IO ()) -> IO ()
withRuntimeDir action = do
  dir <- lookupEnv "XDG_RUNTIME_DIR"
  case dir of
    Just path | not (null path) -> action path
    _ -> failWith "XDG_RUNTIME_DIR is not set"

report :: Outcome -> IO ()
report (Success message) = writeStdout (message <> "\n")
report (Failure message) = failWith message

failWith :: Text -> IO a
failWith message = do
  Utf8.hPutStrLn stderr message
  exitWith (ExitFailure 1)

-- | Flush straight away, so a failed write ends the program with an error
-- instead of being dropped by the flush at exit.
writeStdout :: Text -> IO ()
writeStdout text = Utf8.putStr text >> hFlush stdout

-- | Print the usage message to stderr and exit with code 2.
usageError :: IO a
usageError = do
  Utf8.hPutStr stderr usage
  exitWith (ExitFailure 2)

usage :: Text
usage =
  Text.unlines
    [ "Usage:"
    , "  timebox start <duration> <task>   Start a box. Duration: 25m, 2h or 2h13m, at most 24h."
    , "  timebox stop                      Stop the running box."
    , "  timebox daemon                    Run the daemon (normally started by systemd)."
    , "  timebox --help                    Show this message."
    , "  timebox --version                 Show the version."
    ]
