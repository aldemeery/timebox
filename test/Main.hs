module Main (main) where

import Test.Hspec (hspec)
import Timebox.ArgsSpec qualified

main :: IO ()
main = hspec Timebox.ArgsSpec.spec
