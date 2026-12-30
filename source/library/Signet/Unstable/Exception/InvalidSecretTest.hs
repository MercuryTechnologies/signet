module Signet.Unstable.Exception.InvalidSecretTest where

import qualified Control.Monad.Catch as Exception
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidSecret as InvalidSecret

spec :: (Applicative io) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidSecret" $ do
  Test.describe test "displayException" $ do
    Test.it test "describes the problem" $ do
      Test.assertEq test (Exception.displayException InvalidSecret.MkInvalidSecret) "invalid secret"
