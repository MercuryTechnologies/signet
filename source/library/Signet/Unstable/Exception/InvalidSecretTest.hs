module Signet.Unstable.Exception.InvalidSecretTest where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString.Char8 as Ascii
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidSecret as InvalidSecret

spec :: (Applicative io, Monad tree) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidSecret" $ do
  Test.describe test "show" $ do
    Test.it test "redacts the input" $ do
      let exception = InvalidSecret.MkInvalidSecret $ Ascii.pack "whsec_invalid"
      Test.assertEq test (show exception) "MkInvalidSecret \"<redacted>\""

    Test.it test "adds parentheses when nested" $ do
      let exception = InvalidSecret.MkInvalidSecret $ Ascii.pack "whsec_invalid"
      Test.assertEq test (show (Just exception)) "Just (MkInvalidSecret \"<redacted>\")"

  Test.describe test "displayException" $ do
    Test.it test "does not include the input" $ do
      let exception = InvalidSecret.MkInvalidSecret $ Ascii.pack "whsec_invalid"
      Test.assertEq test (Exception.displayException exception) "invalid secret"
