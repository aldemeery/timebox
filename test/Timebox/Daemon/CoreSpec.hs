{-# LANGUAGE OverloadedStrings #-}

module Timebox.Daemon.CoreSpec (spec) where

import Data.Text (Text)
import Data.Time.Clock.POSIX (POSIXTime)
import Test.Hspec
import Timebox.Daemon.Core
import Timebox.Fixtures (duration, task)

isStarted :: StartResult -> Bool
isStarted (Started _) = True
isStarted (AlreadyRunning _) = False

startBox :: POSIXTime -> Text -> Daemon -> (BoxId, Daemon)
startBox now boxLength daemon = case start now (duration boxLength) (task "test") daemon of
  (Started box, next) -> (box, next)
  (AlreadyRunning _, _) -> error "expected the box to start"

spec :: Spec
spec = describe "Daemon core" $ do
  it "starts a box when idle" $
    fst (start 1000 (duration "10s") (task "test") idle) `shouldSatisfy` isStarted

  it "refuses a second box while one is running, naming the running task" $ do
    let (_, running) = start 1000 (duration "10s") (task "first") idle
    fst (start 1001 (duration "5s") (task "second") running) `shouldBe` AlreadyRunning (task "first")

  it "keeps the box running before its deadline" $ do
    let (box, running) = startBox 1000 "10s" idle
    fst (tick box 1009 running) `shouldBe` StillRunning

  it "says time is up at the deadline" $ do
    let (box, running) = startBox 1000 "10s" idle
    fst (tick box 1010 running) `shouldBe` TimeUp

  it "clears the box when time is up, so a new box can start" $ do
    let (box, running) = startBox 1000 "10s" idle
        (_, timedOut) = tick box 1010 running
    fst (start 1011 (duration "5s") (task "next") timedOut) `shouldSatisfy` isStarted

  it "says time is up at once when the deadline passed long ago, e.g. after a suspend" $ do
    let (box, running) = startBox 1000 "10s" idle
    fst (tick box 5000 running) `shouldBe` TimeUp

  it "leaves the running box untouched when a second start is refused" $ do
    let (box, running) = startBox 1000 "10s" idle
        (_, refused) = start 1001 (duration "5s") (task "second") running
    fst (tick box 1006 refused) `shouldBe` StillRunning
    fst (tick box 1010 refused) `shouldBe` TimeUp
