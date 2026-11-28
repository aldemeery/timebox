module Main (main) where

import Test.Hspec (hspec)
import Timebox.ArgsSpec qualified
import Timebox.ClientSpec qualified
import Timebox.Daemon.CoreSpec qualified
import Timebox.ProtocolSpec qualified
import Timebox.StateFileSpec qualified

main :: IO ()
main = hspec $ do
  Timebox.ArgsSpec.spec
  Timebox.ProtocolSpec.spec
  Timebox.Daemon.CoreSpec.spec
  Timebox.ClientSpec.spec
  Timebox.StateFileSpec.spec
