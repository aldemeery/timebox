module Timebox.Duration
  ( Duration
  , fromSeconds
  , parseDuration
  , renderDuration
  , toSeconds
  ) where

import Control.Monad (guard)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Text qualified as Text

newtype Duration = Duration Int
  deriving (Eq, Show)

parseDuration :: Text -> Maybe Duration
parseDuration = parts 0
  where
    parts total text
      | Text.null text = fromSeconds total
      | otherwise = do
          let (digits, afterDigits) = Text.span isDigit text
          guard (not (Text.null digits))
          (unit, rest) <- Text.uncons afterDigits
          perUnit <- lookup unit [('h', 3600), ('m', 60), ('s', 1)]
          parts (total + read (Text.unpack digits) * perUnit) rest

fromSeconds :: Integer -> Maybe Duration
fromSeconds seconds
  | seconds > 0 && seconds <= maxSeconds = Just (Duration (fromInteger seconds))
  | otherwise = Nothing

renderDuration :: Duration -> Text
renderDuration (Duration seconds) =
  Text.concat
    [ Text.pack (show amount) `Text.snoc` unit
    | (amount, unit) <- [(seconds `div` 3600, 'h'), (seconds `mod` 3600 `div` 60, 'm'), (seconds `mod` 60, 's')]
    , amount > 0
    ]

toSeconds :: Duration -> Int
toSeconds (Duration seconds) = seconds

maxSeconds :: Integer
maxSeconds = 24 * 60 * 60
