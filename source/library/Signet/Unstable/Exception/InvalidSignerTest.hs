module Signet.Unstable.Exception.InvalidSignerTest where

import qualified Control.Monad.Catch as Exception
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidSigner as InvalidSigner

spec :: (Applicative io) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidSigner" $ do
  Test.describe test "displayException" $ do
    Test.it test "describes the problem" $ do
      Test.assertEq test (Exception.displayException InvalidSigner.MkInvalidSigner) "invalid signer"
