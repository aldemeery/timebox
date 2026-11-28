module Timebox.Task
  ( Task
  , mkTask
  , taskText
  ) where

import Data.Char (GeneralCategory (..), generalCategory, isControl)
import Data.Text (Text)
import Data.Text qualified as Text

newtype Task = Task Text
  deriving (Eq, Show)

mkTask :: Text -> Maybe Task
mkTask raw
  | Text.null text = Nothing
  | Text.any unprintable text = Nothing
  | otherwise = Just (Task text)
  where
    text = Text.strip raw

unprintable :: Char -> Bool
unprintable c = isControl c || generalCategory c `elem` [LineSeparator, ParagraphSeparator]

taskText :: Task -> Text
taskText (Task text) = text
