{-# LANGUAGE OverloadedStrings #-}

module Timebox.ClientSpec (spec) where

import Control.Monad (forM_)
import Foreign.C.Error (eACCES, eCONNREFUSED, eNOENT, errnoToIOError)
import Test.Hspec
import Timebox.Client
import Timebox.Fixtures (duration, task)
import Timebox.Protocol (ErrorReason (..), Response (..))

spec :: Spec
spec = describe "Client" $ do
  describe "start" $ do
    it "confirms the box with its task and duration" $
      startOutcome (duration "15m") (task "fix login") Ok `shouldBe` Success "Box started: fix login (15m)"

    it "shows the duration in hours, minutes and seconds, leaving out zero parts" $
      forM_
        [ ("90s", "1m30s")
        , ("120s", "2m")
        , ("90m", "1h30m")
        , ("60m", "1h")
        , ("2h", "2h")
        , ("2h13m", "2h13m")
        , ("3661s", "1h1m1s")
        , ("2h5s", "2h5s")
        ]
        $ \(given, shown) ->
        startOutcome (duration given) (task "fix") Ok `shouldBe` Success ("Box started: fix (" <> shown <> ")")

    it "refuses with the running task and how to stop it when a box is already running" $
      startOutcome (duration "15m") (task "fix login") (Busy (task "write docs"))
        `shouldBe` Failure "A box is already running: write docs. Stop it first with: timebox stop"

    it "shows the daemon's message when it replies with an error" $
      startOutcome (duration "15m") (task "fix login") (Err InvalidRequest) `shouldBe` Failure "invalid request"

    it "treats a reply meant for stop as unexpected" $
      forM_ [Stopped (task "test"), Idle] $ \reply ->
        startOutcome (duration "15m") (task "fix login") reply `shouldBe` unexpectedReply

  describe "connecting" $ do
    it "says the daemon isn't running when its socket is missing or refuses the connection" $
      forM_ [eNOENT, eCONNREFUSED] $ \errno ->
        connectionFailure (errnoToIOError "connect" errno Nothing Nothing)
          `shouldBe` Just (Failure "timebox daemon is not running. Start it with: systemctl --user start timebox")

    it "leaves any other connection error alone" $
      connectionFailure (errnoToIOError "connect" eACCES Nothing Nothing) `shouldBe` Nothing

  describe "stop" $ do
    it "confirms the stopped box with its task" $
      stopOutcome (Stopped (task "test")) `shouldBe` Success "Box stopped: test"

    it "gives a soft warning, not a failure, when nothing is running" $
      stopOutcome Idle `shouldBe` Success "No box is running."

    it "shows the daemon's message when it replies with an error" $
      stopOutcome (Err InvalidRequest) `shouldBe` Failure "invalid request"

    it "treats a reply meant for start as unexpected" $
      forM_ [Ok, Busy (task "test")] $ \reply ->
        stopOutcome reply `shouldBe` unexpectedReply
