module Timebox.Daemon.Core
  ( Daemon
  , BoxId
  , StartResult (..)
  , Tick (..)
  , idle
  , start
  , tick
  ) where

import Data.Time.Clock.POSIX (POSIXTime)
import Timebox.Duration (Duration, toSeconds)
import Timebox.Task (Task)

newtype BoxId = BoxId Int
  deriving (Eq, Show)

data Box = Box
  { boxId :: BoxId
  , boxTask :: Task
  , boxDeadline :: POSIXTime
  }

data Daemon = Daemon
  { nextId :: Int
  , current :: Maybe Box
  }

data StartResult
  = Started BoxId
  | AlreadyRunning Task
  deriving (Eq, Show)

data Tick
  = StillRunning
  | TimeUp
  deriving (Eq, Show)

idle :: Daemon
idle = Daemon {nextId = 0, current = Nothing}

start :: POSIXTime -> Duration -> Task -> Daemon -> (StartResult, Daemon)
start now duration task daemon = case current daemon of
  Just running -> (AlreadyRunning (boxTask running), daemon)
  Nothing -> (Started (boxId box), Daemon {nextId = nextId daemon + 1, current = Just box})
  where
    box =
      Box
        { boxId = BoxId (nextId daemon)
        , boxTask = task
        , boxDeadline = now + fromIntegral (toSeconds duration)
        }

tick :: BoxId -> POSIXTime -> Daemon -> (Tick, Daemon)
tick _ now daemon = case current daemon of
  Just box | now >= boxDeadline box -> (TimeUp, daemon {current = Nothing})
  _ -> (StillRunning, daemon)
