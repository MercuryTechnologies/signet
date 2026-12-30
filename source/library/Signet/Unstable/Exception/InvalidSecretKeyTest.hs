module Signet.Unstable.Exception.InvalidSecretKeyTest where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString.Char8 as Ascii
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidSecretKey as InvalidSecretKey

spec :: (Applicative io, Monad tree) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidSecretKey" $ do
  Test.describe test "show" $ do
    Test.it test "redacts the input" $ do
      let exception = InvalidSecretKey.MkInvalidSecretKey $ Ascii.pack "whsk_invalid"
      Test.assertEq test (show exception) "MkInvalidSecretKey \"<redacted>\""

    Test.it test "adds parentheses when nested" $ do
      let exception = InvalidSecretKey.MkInvalidSecretKey $ Ascii.pack "whsk_invalid"
      Test.assertEq test (show (Just exception)) "Just (MkInvalidSecretKey \"<redacted>\")"

  Test.describe test "displayException" $ do
    Test.it test "does not include the input" $ do
      let exception = InvalidSecretKey.MkInvalidSecretKey $ Ascii.pack "whsk_invalid"
      Test.assertEq test (Exception.displayException exception) "invalid secret key"
