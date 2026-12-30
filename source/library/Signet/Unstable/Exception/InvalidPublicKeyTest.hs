module Signet.Unstable.Exception.InvalidPublicKeyTest where

import qualified Control.Monad.Catch as Exception
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidPublicKey as InvalidPublicKey

spec :: (Applicative io) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidPublicKey" $ do
  Test.describe test "displayException" $ do
    Test.it test "describes the problem" $ do
      Test.assertEq test (Exception.displayException InvalidPublicKey.MkInvalidPublicKey) "invalid public key"
