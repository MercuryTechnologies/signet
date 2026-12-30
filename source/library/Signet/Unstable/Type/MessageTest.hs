module Signet.Unstable.Type.MessageTest where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteArray.Encoding as Encoding
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Ascii
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidId as InvalidId
import qualified Signet.Unstable.Exception.InvalidMessage as InvalidMessage
import qualified Signet.Unstable.Exception.InvalidTimestamp as InvalidTimestamp
import qualified Signet.Unstable.Extra.Either as Either
import qualified Signet.Unstable.Type.EndpointId as EndpointId
import qualified Signet.Unstable.Type.Id as Id
import qualified Signet.Unstable.Type.Message as Message
import qualified Signet.Unstable.Type.Payload as Payload
import qualified Signet.Unstable.Type.Timestamp as Timestamp

spec :: (Exception.MonadThrow io, Monad tree) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Type.Message" $ do
  Test.describe test "parse" $ do
    Test.it test "fails with an empty ID" $ do
      let result = Message.parse $ Ascii.pack ".0.p"
      Test.assertEq test result (Left (InvalidMessage.InvalidId $ InvalidId.MkInvalidId ByteString.empty))

    Test.it test "fails with invalid timestamp" $ do
      let timestamp = Ascii.pack "invalid"
      let byteString = Ascii.pack "i." <> timestamp <> Ascii.pack ".p"
      let result = Message.parse byteString
      Test.assertEq test result (Left (InvalidMessage.InvalidTimestamp $ InvalidTimestamp.MkInvalidTimestamp timestamp))

    Test.it test "succeeds with valid input" $ do
      let result = Message.parse $ Ascii.pack "i.0.p"
      id_ <- Either.throw . Id.parse $ Ascii.pack "i"
      timestamp <- Either.throw . Timestamp.parse $ Ascii.pack "0"
      let payload = Payload.MkPayload $ Ascii.pack "p"
      Test.assertEq
        test
        result
        ( Right
            Message.MkMessage
              { Message.id_ = id_,
                Message.timestamp = timestamp,
                Message.payload = payload
              }
        )

  Test.describe test "render" $ do
    Test.it test "returns the correct ByteString representation" $ do
      id_ <- Either.throw . Id.parse $ Ascii.pack "i"
      timestamp <- Either.throw . Timestamp.parse $ Ascii.pack "0"
      let payload = Payload.MkPayload $ Ascii.pack "p"
      let message =
            Message.MkMessage
              { Message.id_ = id_,
                Message.timestamp = timestamp,
                Message.payload = payload
              }
      Test.assertEq test (Message.render message) (Ascii.pack "i.0.p")

  Test.describe test "hashForEndpoint" $ do
    Test.it test "matches the Standard Webhooks example" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "ep_2fVZdC8Kx9TR4ZoCqHWt3NnLgRb"
      message <- Either.throw . Message.parse $ Ascii.pack "msg_2KWPBgLlAfxdpx2AI54pPJ85f4W.1674087231.{\"type\":\"contact.created\",\"timestamp\":\"2022-11-03T20:26:10.344522Z\",\"data\":{\"id\":\"1f81eb52-5198-4599-803e-771906343485\"}}"
      Test.assertEq
        test
        (Encoding.convertToBase Encoding.Base64 $ Message.hashForEndpoint endpointId message)
        (Ascii.pack "YXCi5iN+rjB+iEb6bvg1XbWbVBL+r2S+as3k3n1Ih/A=")
