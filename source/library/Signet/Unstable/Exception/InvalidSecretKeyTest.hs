module Signet.Unstable.Exception.InvalidSecretKeyTest where

import qualified Control.Monad.Catch as Exception
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidSecretKey as InvalidSecretKey

spec :: (Applicative io) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidSecretKey" $ do
  Test.describe test "displayException" $ do
    Test.it test "describes the problem" $ do
      Test.assertEq test (Exception.displayException InvalidSecretKey.MkInvalidSecretKey) "invalid secret key"
