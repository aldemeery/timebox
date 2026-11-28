module Timebox.Fixtures
  ( duration
  , task
  ) where

import Data.Text (Text)
import Timebox.Duration (Duration, parseDuration)
import Timebox.Task (Task, mkTask)

duration :: Text -> Duration
duration text = maybe (error ("bad test duration: " ++ show text)) id (parseDuration text)

task :: Text -> Task
task text = maybe (error ("bad test task: " ++ show text)) id (mkTask text)
