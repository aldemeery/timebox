{-# LANGUAGE OverloadedStrings #-}

module Timebox.StateFile (renderState) where

import Data.ByteString (ByteString)
import Data.Text qualified as Text
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock.POSIX (POSIXTime)
import Timebox.Task (Task, taskText)

renderState :: POSIXTime -> Task -> ByteString
renderState deadline task =
  encodeUtf8 (Text.pack (show (ceiling deadline :: Integer)) <> " " <> taskText task <> "\n")
