module Signet.Unstable.Type.EndpointIdTest where

import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Ascii
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidEndpointId as InvalidEndpointId
import qualified Signet.Unstable.Type.EndpointId as EndpointId

spec :: (Applicative io, Monad tree) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Type.EndpointId" $ do
  Test.describe test "parse" $ do
    Test.it test "fails with empty input" $ do
      let result = EndpointId.parse ByteString.empty
      Test.assertEq test result (Left $ InvalidEndpointId.MkInvalidEndpointId ByteString.empty)

    Test.it test "fails with input containing separator" $ do
      let byteString = Ascii.pack "invalid.id"
      let result = EndpointId.parse byteString
      Test.assertEq test result (Left $ InvalidEndpointId.MkInvalidEndpointId byteString)

    Test.it test "succeeds with valid input" $ do
      let byteString = Ascii.pack "valid-id"
      let result = EndpointId.parse byteString
      Test.assertEq test result (Right $ EndpointId.MkEndpointId byteString)

  Test.describe test "render" $ do
    Test.it test "returns the original ByteString" $ do
      let byteString = Ascii.pack "valid-id"
      let endpointId = EndpointId.MkEndpointId byteString
      Test.assertEq test (EndpointId.render endpointId) byteString
