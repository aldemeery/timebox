{-# LANGUAGE OverloadedStrings #-}

module Timebox.StateFileSpec (spec) where

import Data.Text.Encoding (encodeUtf8)
import Test.Hspec
import Timebox.Fixtures (task)
import Timebox.StateFile

spec :: Spec
spec = describe "State file" $ do
  it "holds the deadline in epoch seconds and the task, as one line" $
    renderState 1735400000 (task "fix login") `shouldBe` "1735400000 fix login\n"

  it "rounds a fractional deadline up, so the prompt never ends before the alarm" $
    renderState 1735400000.25 (task "fix login") `shouldBe` "1735400001 fix login\n"

  it "writes the task as UTF-8" $
    renderState 1735400000 (task "café ☕") `shouldBe` encodeUtf8 "1735400000 café ☕\n"
