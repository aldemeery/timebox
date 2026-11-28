{-# LANGUAGE OverloadedStrings #-}

module Timebox.Protocol
  ( Request (..)
  , Response (..)
  , ErrorReason (..)
  , reasonText
  , renderRequest
  , parseRequest
  , renderResponse
  , parseResponse
  ) where

import Control.Monad (guard)
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Timebox.Duration (Duration, fromSeconds, toSeconds)
import Timebox.Task (Task, mkTask, taskText)

data Request
  = StartRequest Duration Task
  | StopRequest
  deriving (Eq, Show)

data Response
  = Ok
  | Busy Task
  | Err ErrorReason
  | Stopped Task
  | Idle
  deriving (Eq, Show)

data ErrorReason
  = InvalidRequest
  deriving (Eq, Show, Enum, Bounded)

reasonText :: ErrorReason -> Text
reasonText InvalidRequest = "invalid request"

renderRequest :: Request -> ByteString
renderRequest (StartRequest duration task) =
  encodeUtf8 (Text.unwords ["START", Text.pack (show (toSeconds duration)), taskText task])
renderRequest StopRequest = "STOP"

parseRequest :: ByteString -> Maybe Request
parseRequest line = do
  text <- decode line
  case text of
    "STOP" -> Just StopRequest
    _ -> do
      rest <- Text.stripPrefix "START " text
      let (digits, afterDigits) = Text.span isDigit rest
      guard (not (Text.null digits))
      taskPart <- Text.stripPrefix " " afterDigits
      StartRequest <$> fromSeconds (read (Text.unpack digits)) <*> mkTask taskPart

renderResponse :: Response -> ByteString
renderResponse response = encodeUtf8 $ case response of
  Ok -> "OK"
  Busy task -> "BUSY " <> taskText task
  Err reason -> "ERR " <> reasonText reason
  Stopped task -> "STOPPED " <> taskText task
  Idle -> "IDLE"

parseResponse :: ByteString -> Maybe Response
parseResponse line = do
  text <- decode line
  case text of
    "OK" -> Just Ok
    "IDLE" -> Just Idle
    _
      | Just running <- Text.stripPrefix "BUSY " text -> Busy <$> mkTask running
      | Just stopped <- Text.stripPrefix "STOPPED " text -> Stopped <$> mkTask stopped
      | Just message <- Text.stripPrefix "ERR " text -> Err <$> lookup message reasons
      | otherwise -> Nothing
  where
    reasons = [(reasonText reason, reason) | reason <- [minBound .. maxBound]]

decode :: ByteString -> Maybe Text
decode = either (const Nothing) Just . decodeUtf8'
