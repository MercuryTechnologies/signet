module Signet.Unstable.Exception.InvalidSignerTest where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString.Char8 as Ascii
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidSigner as InvalidSigner

spec :: (Applicative io, Monad tree) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Exception.InvalidSigner" $ do
  Test.describe test "show" $ do
    Test.it test "redacts the input" $ do
      let exception = InvalidSigner.MkInvalidSigner $ Ascii.pack "whsec_invalid"
      Test.assertEq test (show exception) "MkInvalidSigner \"<redacted>\""

    Test.it test "adds parentheses when nested" $ do
      let exception = InvalidSigner.MkInvalidSigner $ Ascii.pack "whsec_invalid"
      Test.assertEq test (show (Just exception)) "Just (MkInvalidSigner \"<redacted>\")"

  Test.describe test "displayException" $ do
    Test.it test "does not include the input" $ do
      let exception = InvalidSigner.MkInvalidSigner $ Ascii.pack "whsec_invalid"
      Test.assertEq test (Exception.displayException exception) "invalid signer"
