module Main (main) where

import System.Exit (ExitCode (..), exitWith)
import System.IO (hPutStr, stderr)

main :: IO ()
main = usageError

-- | Print the usage message to stderr and exit with code 2.
usageError :: IO a
usageError = do
  hPutStr stderr usage
  exitWith (ExitFailure 2)

usage :: String
usage =
  unlines
    [ "Usage:"
    , "  timebox start <duration> <task>   Start a box. Duration: 15m or 90s, at most 24 hours."
    , "  timebox stop                      Stop the running box."
    , "  timebox daemon                    Run the daemon (normally started by systemd)."
    ]
