module Signet.Unstable.Exception.InvalidVerifierTest where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString.Char8 as Ascii
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidVerifier as InvalidVerifier

spec :: (Applicative io, Monad tree) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidVerifier" $ do
  Test.describe test "show" $ do
    Test.it test "redacts the input" $ do
      let exception = InvalidVerifier.MkInvalidVerifier $ Ascii.pack "whsec_invalid"
      Test.assertEq test (show exception) "MkInvalidVerifier \"<redacted>\""

    Test.it test "adds parentheses when nested" $ do
      let exception = InvalidVerifier.MkInvalidVerifier $ Ascii.pack "whsec_invalid"
      Test.assertEq test (show (Just exception)) "Just (MkInvalidVerifier \"<redacted>\")"

  Test.describe test "displayException" $ do
    Test.it test "does not include the input" $ do
      let exception = InvalidVerifier.MkInvalidVerifier $ Ascii.pack "whsec_invalid"
      Test.assertEq test (Exception.displayException exception) "invalid verifier"
