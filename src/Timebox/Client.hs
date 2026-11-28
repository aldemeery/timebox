{-# LANGUAGE OverloadedStrings #-}

module Timebox.Client
  ( Outcome (..)
  , startOutcome
  , stopOutcome
  , connectionFailure
  , unexpectedReply
  ) where

import Control.Exception (IOException)
import System.IO.Error (isDoesNotExistError)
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
startOutcome _ _ (Stopped _) = unexpectedReply
startOutcome _ _ Idle = unexpectedReply

stopOutcome :: Response -> Outcome
stopOutcome (Stopped task) = Success ("Box stopped: " <> taskText task)
stopOutcome Idle = Success "No box is running."
stopOutcome (Err reason) = Failure (reasonText reason)
stopOutcome Ok = unexpectedReply
stopOutcome (Busy _) = unexpectedReply

connectionFailure :: IOException -> Maybe Outcome
connectionFailure e
  | isDoesNotExistError e =
      Just (Failure "timebox daemon is not running. Start it with: systemctl --user start timebox")
  | otherwise = Nothing

unexpectedReply :: Outcome
unexpectedReply = Failure "timebox daemon sent an unexpected reply"
