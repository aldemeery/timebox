{-# LANGUAGE OverloadedStrings #-}

module Timebox.ArgsSpec (spec) where

import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Test.Hspec
import Timebox.Args
import Timebox.Duration (toSeconds)
import Timebox.Task (taskText)

parse :: [Text] -> Maybe Command
parse = parseArgs . map encodeUtf8

start :: [Text] -> Maybe (Int, Text)
start args = case parse args of
  Just (Start duration task) -> Just (toSeconds duration, taskText task)
  _ -> Nothing

spec :: Spec
spec = describe "parseArgs" $ do
  describe "start" $ do
    it "reads a duration in minutes" $
      start ["start", "15m", "fix"] `shouldBe` Just (900, "fix")

    it "reads a duration in seconds" $
      start ["start", "90s", "fix"] `shouldBe` Just (90, "fix")

    it "reads a duration in hours" $
      start ["start", "2h", "fix"] `shouldBe` Just (7200, "fix")

    it "reads a duration that combines hours, minutes and seconds" $
      forM_ [("2h13m", 7980), ("1h30m", 5400), ("1m30s", 90), ("2h5s", 7205), ("1h2m3s", 3723), ("1h0m", 3600)] $ \(given, seconds) ->
        start ["start", given, "fix"] `shouldBe` Just (seconds, "fix")

    it "adds up the parts of a combined duration, in any order" $
      forM_ [("13m2h", 7980), ("30s1m", 90), ("1h1h", 7200), ("1h30m1h", 9000), ("5m5m", 600)] $ \(given, seconds) ->
        start ["start", given, "fix"] `shouldBe` Just (seconds, "fix")

    it "rejects a combined duration that is malformed" $
      forM_ ["1h30", "h30m", "1hm", "1h 30m", "1h-30m", "1h+30m", "1H30m", "0h0m"] $ \duration ->
        parse ["start", duration, "fix"] `shouldBe` Nothing

    it "rejects a zero duration" $
      forM_ ["0m", "0s", "00m"] $ \duration ->
        parse ["start", duration, "fix"] `shouldBe` Nothing

    it "accepts a duration of up to 24 hours" $ do
      start ["start", "1440m", "fix"] `shouldBe` Just (86400, "fix")
      start ["start", "86400s", "fix"] `shouldBe` Just (86400, "fix")
      start ["start", "24h", "fix"] `shouldBe` Just (86400, "fix")
      start ["start", "23h59m60s", "fix"] `shouldBe` Just (86400, "fix")

    it "rejects a duration over 24 hours, however large" $
      forM_ ["1441m", "86401s", "25h", "24h1s", "18446744073709551676s", "1h18446744073709551676s"] $ \duration ->
        parse ["start", duration, "fix"] `shouldBe` Nothing

    it "joins the remaining arguments into one task, so quotes are optional" $ do
      start ["start", "15m", "fix", "login"] `shouldBe` Just (900, "fix login")
      start ["start", "15m", "fix login"] `shouldBe` Just (900, "fix login")

    it "rejects a missing task" $
      parse ["start", "15m"] `shouldBe` Nothing

    it "rejects a task that is empty or only whitespace" $
      forM_ [[""], [" "], ["", ""], ["\t"]] $ \taskWords ->
        parse (["start", "15m"] ++ taskWords) `shouldBe` Nothing

    it "trims whitespace around the task" $ do
      start ["start", "15m", "  fix login "] `shouldBe` Just (900, "fix login")
      start ["start", "15m", "", "fix", ""] `shouldBe` Just (900, "fix")

    it "trims a line break around the task before checking for line breaks" $ do
      start ["start", "15m", "fix\n"] `shouldBe` Just (900, "fix")
      start ["start", "15m", "\r\nfix"] `shouldBe` Just (900, "fix")

    it "rejects a task containing a line break" $
      forM_ ["fix\nlogin", "fix\rlogin", "fix\r\nlogin"] $ \task ->
        parse ["start", "15m", task] `shouldBe` Nothing

    it "rejects a task containing a control character or a line separator" $
      forM_ ["fix\tlogin", "\ESC[2Jfix", "fix\vlogin", "fix\flogin", "fix\DELlogin", "fix\x85login", "fix\x2028login", "fix\x2029login"] $ \task ->
        parse ["start", "15m", task] `shouldBe` Nothing

    it "decodes the task as UTF-8, whatever the locale" $
      start ["start", "15m", "café ☕"] `shouldBe` Just (900, "café ☕")

    it "rejects an argument that is not valid UTF-8" $
      parseArgs ["start", "15m", ByteString.pack [0x63, 0x61, 0x66, 0xe9]] `shouldBe` Nothing

    it "rejects a duration that is not digits followed by s, m or h" $
      forM_ ["15", "15d", "abc", "m", "1.5m", "-5m", "+5m", "15M", "2H", " 15m", "١٥m", ""] $ \duration ->
        parse ["start", duration, "fix"] `shouldBe` Nothing

  describe "stop" $ do
    it "reads stop" $
      parse ["stop"] `shouldBe` Just Stop

    it "rejects arguments after stop" $
      parse ["stop", "now"] `shouldBe` Nothing

  describe "daemon" $ do
    it "reads daemon" $
      parse ["daemon"] `shouldBe` Just Daemon

    it "rejects arguments after daemon" $
      parse ["daemon", "--foreground"] `shouldBe` Nothing

  describe "--help and --version" $ do
    it "reads --help" $
      parse ["--help"] `shouldBe` Just Help

    it "reads --version" $
      parse ["--version"] `shouldBe` Just Version

    it "rejects --help or --version with any other argument" $
      forM_
        [ ["--help", "start"]
        , ["start", "--help"]
        , ["start", "15m", "--help"]
        , ["start", "15m", "fix", "--version"]
        , ["--version", "stop"]
        , ["stop", "--version"]
        ]
        $ \args -> parse args `shouldBe` Nothing

    it "allows --help inside a quoted task" $
      start ["start", "15m", "read --help output"] `shouldBe` Just (900, "read --help output")

  it "rejects a missing or unknown subcommand" $
    forM_ [[], ["start"], ["begin", "15m", "fix"], ["Stop"], ["-h"]] $ \args ->
      parse args `shouldBe` Nothing
