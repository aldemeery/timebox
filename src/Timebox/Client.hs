{-# LANGUAGE OverloadedStrings #-}

module Timebox.Client
  ( Outcome (..)
  , startOutcome
  , unexpectedReply
  ) where

import Data.Text (Text)
import Timebox.Duration (Duration, renderDuration)
import Timebox.Protocol (Response (..), reasonText)
import Timebox.Task (Task, taskText)

data Outcome
  = Success Text
  | Failure Text
  deriving (Eq, Show)

startOutcome :: Duration -> Task -> Response -> Outcome
startOutcome duration task Ok =
  Success ("Box started: " <> taskText task <> " (" <> renderDuration duration <> ")")
startOutcome _ _ (Busy running) =
  Failure ("A box is already running: " <> taskText running <> ". Stop it first with: timebox stop")
startOutcome _ _ (Err reason) = Failure (reasonText reason)

unexpectedReply :: Outcome
unexpectedReply = Failure "timebox daemon sent an unexpected reply"
