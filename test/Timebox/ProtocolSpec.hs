{-# LANGUAGE OverloadedStrings #-}

module Timebox.ProtocolSpec (spec) where

import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Test.Hspec
import Timebox.Fixtures (duration, task)
import Timebox.Protocol

spec :: Spec
spec = describe "Protocol" $ do
  describe "requests" $ do
    it "renders START with the duration in seconds and the task" $
      renderRequest (StartRequest (duration "15m") (task "fix login")) `shouldBe` "START 900 fix login"

    it "parses START, taking the task as everything after the second space" $
      parseRequest "START 900 fix login" `shouldBe` Just (StartRequest (duration "15m") (task "fix login"))

    it "rejects a request that is malformed or invalid" $
      forM_
        [ ""
        , "START"
        , "START 900"
        , "START 900 "
        , "START 0 fix"
        , "START 86401 fix"
        , "START abc fix"
        , "START -5 fix"
        , "START 900\tfix"
        , "start 900 fix"
        , "START 900 \ESC[2Jfix"
        , "BEGIN 900 fix"
        , ByteString.pack [0x53, 0x54, 0x41, 0x52, 0x54, 0x20, 0x39, 0x20, 0xff]
        ]
        $ \line -> parseRequest line `shouldBe` Nothing

    it "renders STOP" $
      renderRequest StopRequest `shouldBe` "STOP"

    it "parses STOP" $
      parseRequest "STOP" `shouldBe` Just StopRequest

    it "rejects STOP with anything else on the line" $
      forM_ ["STOP now", "STOP ", "stop", " STOP"] $ \line ->
        parseRequest line `shouldBe` Nothing

  describe "responses" $ do
    it "renders OK, BUSY with the running task, and ERR with a message" $ do
      renderResponse Ok `shouldBe` "OK"
      renderResponse (Busy (task "fix login")) `shouldBe` "BUSY fix login"
      renderResponse (Err InvalidRequest) `shouldBe` "ERR invalid request"

    it "renders STOPPED with the stopped task, and IDLE" $ do
      renderResponse (Stopped (task "fix login")) `shouldBe` "STOPPED fix login"
      renderResponse Idle `shouldBe` "IDLE"

    it "parses OK, BUSY and ERR" $ do
      parseResponse "OK" `shouldBe` Just Ok
      parseResponse "BUSY fix login" `shouldBe` Just (Busy (task "fix login"))
      parseResponse "ERR invalid request" `shouldBe` Just (Err InvalidRequest)

    it "parses STOPPED and IDLE" $ do
      parseResponse "STOPPED fix login" `shouldBe` Just (Stopped (task "fix login"))
      parseResponse "IDLE" `shouldBe` Just Idle

    it "rejects an unexpected response" $
      forM_
        [ ""
        , "ok"
        , "OK extra"
        , "BUSY"
        , "BUSY "
        , "ERR"
        , "ERR "
        , "ERR   "
        , "ERR something else"
        , "ERR \ESC[2Jinvalid request"
        , "STOPPED"
        , "STOPPED "
        , "IDLE now"
        , "NOPE"
        , ByteString.pack [0x45, 0x52, 0x52, 0x20, 0xff]
        ]
        $ \line ->
        parseResponse line `shouldBe` Nothing
