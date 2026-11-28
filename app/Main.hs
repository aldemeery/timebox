module Main (main) where

import Data.Version (showVersion)
import PackageInfo_timebox (version)
import System.Exit (ExitCode (..), die, exitWith)
import System.IO (hFlush, hPutStr, stderr, stdout)
import System.Posix.Env.ByteString (getArgs)
import Timebox.Args (Command (..), parseArgs)

main :: IO ()
main = do
  args <- getArgs
  case parseArgs args of
    Nothing -> usageError
    Just Help -> writeStdout usage
    Just Version -> writeStdout ("timebox " ++ showVersion version ++ "\n")
    Just command@Start {} -> writeStdout (show command ++ "\n")
    Just Stop -> writeStdout (show Stop ++ "\n")
    Just Daemon -> die "timebox daemon is not implemented yet"

-- | Flush straight away, so a failed write ends the program with an error
-- instead of being dropped by the flush at exit.
writeStdout :: String -> IO ()
writeStdout text = putStr text >> hFlush stdout

-- | Print the usage message to stderr and exit with code 2.
usageError :: IO a
usageError = do
  hPutStr stderr usage
  exitWith (ExitFailure 2)

usage :: String
usage =
  unlines
    [ "Usage:"
    , "  timebox start <duration> <task>   Start a box. Duration: 90s, 15m or 2h, at most 24h."
    , "  timebox stop                      Stop the running box."
    , "  timebox daemon                    Run the daemon (normally started by systemd)."
    , "  timebox --help                    Show this message."
    , "  timebox --version                 Show the version."
    ]
