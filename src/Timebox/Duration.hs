module Timebox.Duration
  ( Duration
  , parseDuration
  , toSeconds
  ) where

import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text

newtype Duration = Duration Int
  deriving (Eq, Show)

parseDuration :: Text -> Maybe Duration
parseDuration text = case Text.span isDigit text of
  (digits, unit)
    | not (Text.null digits), [u] <- Text.unpack unit -> do
        perUnit <- lookup u [('s', 1), ('m', 60), ('h', 3600)]
        fromSeconds (read (Text.unpack digits) * perUnit)
  _ -> Nothing

fromSeconds :: Integer -> Maybe Duration
fromSeconds seconds
  | seconds > 0 && seconds <= maxSeconds = Just (Duration (fromInteger seconds))
  | otherwise = Nothing

toSeconds :: Duration -> Int
toSeconds (Duration seconds) = seconds

maxSeconds :: Integer
maxSeconds = 24 * 60 * 60
