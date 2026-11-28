module Timebox.Daemon.Core
  ( Daemon
  , BoxId
  , StartResult (..)
  , StopResult (..)
  , Tick (..)
  , idle
  , start
  , stop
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
  = Started BoxId POSIXTime
  | AlreadyRunning Task
  deriving (Eq, Show)

data StopResult
  = StoppedBox Task
  | NothingRunning
  deriving (Eq, Show)

data Tick
  = StillRunning
  | TimeUp
  | Gone
  deriving (Eq, Show)

idle :: Daemon
idle = Daemon {nextId = 0, current = Nothing}

start :: POSIXTime -> Duration -> Task -> Daemon -> (StartResult, Daemon)
start now duration task daemon = case current daemon of
  Just running -> (AlreadyRunning (boxTask running), daemon)
  Nothing -> (Started (boxId box) (boxDeadline box), Daemon {nextId = nextId daemon + 1, current = Just box})
  where
    box =
      Box
        { boxId = BoxId (nextId daemon)
        , boxTask = task
        , boxDeadline = now + fromIntegral (toSeconds duration)
        }

stop :: Daemon -> (StopResult, Daemon)
stop daemon = case current daemon of
  Just box -> (StoppedBox (boxTask box), daemon {current = Nothing})
  Nothing -> (NothingRunning, daemon)

tick :: BoxId -> POSIXTime -> Daemon -> (Tick, Daemon)
tick timer now daemon = case current daemon of
  Nothing -> (Gone, daemon)
  Just box
    | boxId box /= timer -> (Gone, daemon)
    | now >= boxDeadline box -> (TimeUp, daemon {current = Nothing})
    | otherwise -> (StillRunning, daemon)
