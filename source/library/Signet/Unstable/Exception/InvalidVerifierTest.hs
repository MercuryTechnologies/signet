module Signet.Unstable.Exception.InvalidVerifierTest where

import qualified Control.Monad.Catch as Exception
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidVerifier as InvalidVerifier

spec :: (Applicative io) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidVerifier" $ do
  Test.describe test "displayException" $ do
    Test.it test "describes the problem" $ do
      Test.assertEq test (Exception.displayException InvalidVerifier.MkInvalidVerifier) "invalid verifier"
