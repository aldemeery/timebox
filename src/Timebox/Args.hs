{-# LANGUAGE OverloadedStrings #-}

module Timebox.Args
  ( Command (..)
  , parseArgs
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8')
import Timebox.Duration (Duration, parseDuration)
import Timebox.Task (Task, mkTask)

data Command
  = Start Duration Task
  | Stop
  | Daemon
  | Help
  | Version
  deriving (Eq, Show)

parseArgs :: [ByteString] -> Maybe Command
parseArgs = either (const Nothing) parseTextArgs . traverse decodeUtf8'

parseTextArgs :: [Text] -> Maybe Command
parseTextArgs ["--help"] = Just Help
parseTextArgs ["--version"] = Just Version
parseTextArgs ["stop"] = Just Stop
parseTextArgs ["daemon"] = Just Daemon
parseTextArgs ("start" : duration : taskWords)
  | any (`elem` ["--help", "--version"]) taskWords = Nothing
  | otherwise = Start <$> parseDuration duration <*> mkTask (Text.unwords taskWords)
parseTextArgs _ = Nothing
