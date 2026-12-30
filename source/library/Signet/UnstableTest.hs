module Signet.UnstableTest where

import qualified Control.Monad.Catch as Exception
import qualified Control.Monad.IO.Class as MonadIO
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Ascii
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Time as Time
import qualified Heck as Test
import qualified Signet.Unstable as Signet
import qualified Signet.Unstable.Exception.InvalidId as InvalidId
import qualified Signet.Unstable.Exception.InvalidSignature as InvalidSignature
import qualified Signet.Unstable.Exception.InvalidSymmetricSignature as InvalidSymmetricSignature
import qualified Signet.Unstable.Exception.InvalidTimestamp as InvalidTimestamp
import qualified Signet.Unstable.Exception.SignetException as SignetException
import qualified Signet.Unstable.Exception.ToleranceException as ToleranceException
import qualified Signet.Unstable.Exception.VerificationException as VerificationException
import qualified Signet.Unstable.Extra.Either as Either
import qualified Signet.Unstable.Type.EndpointId as EndpointId
import qualified Signet.Unstable.Type.Id as Id
import qualified Signet.Unstable.Type.Message as Message
import qualified Signet.Unstable.Type.Payload as Payload
import qualified Signet.Unstable.Type.PublicKey as PublicKey
import qualified Signet.Unstable.Type.Secret as Secret
import qualified Signet.Unstable.Type.SecretKey as SecretKey
import qualified Signet.Unstable.Type.Signature as Signature
import qualified Signet.Unstable.Type.Signatures as Signatures
import qualified Signet.Unstable.Type.Signer as Signer
import qualified Signet.Unstable.Type.Timestamp as Timestamp
import qualified Signet.Unstable.Type.Tolerance as Tolerance
import qualified Signet.Unstable.Type.Verifier as Verifier

spec :: (Exception.MonadCatch io, MonadIO.MonadIO io, Monad tree) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable" $ do
  Test.describe test "verifyWebhookText" $ do
    Test.it test "succeeds with a valid signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      now <- MonadIO.liftIO Time.getCurrentTime
      signer <- Either.throw . Signer.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      let message =
            Message.MkMessage
              { Message.id_ = Id.MkId $ Ascii.pack "i",
                Message.timestamp = Timestamp.MkTimestamp now,
                Message.payload = Payload.MkPayload $ Ascii.pack "Hello, world!"
              }
      let signature = Signer.sign signer message
      result <-
        Signet.verifyWebhookText
          (pure verifier)
          (Text.pack "i")
          (Text.decodeUtf8 . Timestamp.render $ Timestamp.MkTimestamp now)
          (Text.pack "Hello, world!")
          (Text.decodeUtf8 $ Signature.render signature)
      Test.assertEq test result (verifier, signature)

    Test.it test "succeeds with a v2a signature" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "e"
      secretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      now <- MonadIO.liftIO Time.getCurrentTime
      let message =
            Message.MkMessage
              { Message.id_ = Id.MkId $ Ascii.pack "i",
                Message.timestamp = Timestamp.MkTimestamp now,
                Message.payload = Payload.MkPayload $ Ascii.pack "Hello, world!"
              }
      let signature = Signer.sign (Signer.AsymmetricV2 endpointId secretKey) message
      let verifier = Verifier.AsymmetricV2 endpointId publicKey
      result <-
        Signet.verifyWebhookText
          (pure verifier)
          (Text.pack "i")
          (Text.decodeUtf8 . Timestamp.render $ Timestamp.MkTimestamp now)
          (Text.pack "Hello, world!")
          (Text.decodeUtf8 $ Signature.render signature)
      Test.assertEq test result (verifier, signature)

    Test.it test "fails with an expired timestamp" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      timestamp <- Either.throw . Timestamp.parse $ Ascii.pack "0"
      result <-
        Exception.try $
          Signet.verifyWebhookText
            (pure verifier)
            (Text.pack "i")
            (Text.pack "0")
            (Text.pack "Hello, world!")
            (Text.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.ToleranceException $ ToleranceException.MkToleranceException timestamp))

    Test.it test "fails with a wrong signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      now <- MonadIO.liftIO Time.getCurrentTime
      result <-
        Exception.try $
          Signet.verifyWebhookText
            (pure verifier)
            (Text.pack "i")
            (Text.decodeUtf8 . Timestamp.render $ Timestamp.MkTimestamp now)
            (Text.pack "Hello, world!")
            (Text.pack "v1,0000000000000000000000000000000000000000000=")
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException . Id.MkId $ Ascii.pack "i"))

  Test.describe test "verifyWebhookByteString" $ do
    Test.it test "succeeds with a valid signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      now <- MonadIO.liftIO Time.getCurrentTime
      signer <- Either.throw . Signer.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      let message =
            Message.MkMessage
              { Message.id_ = Id.MkId $ Ascii.pack "i",
                Message.timestamp = Timestamp.MkTimestamp now,
                Message.payload = Payload.MkPayload $ Ascii.pack "Hello, world!"
              }
      let signature = Signer.sign signer message
      result <-
        Signet.verifyWebhookByteString
          (pure verifier)
          (Ascii.pack "i")
          (Timestamp.render $ Timestamp.MkTimestamp now)
          (Ascii.pack "Hello, world!")
          (Signature.render signature)
      Test.assertEq test result (verifier, signature)

    Test.it test "succeeds with a v2a signature" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "e"
      secretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      now <- MonadIO.liftIO Time.getCurrentTime
      let message =
            Message.MkMessage
              { Message.id_ = Id.MkId $ Ascii.pack "i",
                Message.timestamp = Timestamp.MkTimestamp now,
                Message.payload = Payload.MkPayload $ Ascii.pack "Hello, world!"
              }
      let signature = Signer.sign (Signer.AsymmetricV2 endpointId secretKey) message
      let verifier = Verifier.AsymmetricV2 endpointId publicKey
      result <-
        Signet.verifyWebhookByteString
          (pure verifier)
          (Ascii.pack "i")
          (Timestamp.render $ Timestamp.MkTimestamp now)
          (Ascii.pack "Hello, world!")
          (Signature.render signature)
      Test.assertEq test result (verifier, signature)

    Test.it test "fails with an expired timestamp" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      timestamp <- Either.throw . Timestamp.parse $ Ascii.pack "0"
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (pure verifier)
            (Ascii.pack "i")
            (Ascii.pack "0")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.ToleranceException $ ToleranceException.MkToleranceException timestamp))

    Test.it test "fails with a wrong signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      now <- MonadIO.liftIO Time.getCurrentTime
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (pure verifier)
            (Ascii.pack "i")
            (Timestamp.render $ Timestamp.MkTimestamp now)
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,0000000000000000000000000000000000000000000=")
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException . Id.MkId $ Ascii.pack "i"))

    Test.it test "fails with an invalid ID" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (pure verifier)
            (Ascii.pack "invalid.id")
            (Ascii.pack "0")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.InvalidIdException . InvalidId.MkInvalidId $ Ascii.pack "invalid.id"))

    Test.it test "fails with an empty ID" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (pure verifier)
            ByteString.empty
            (Ascii.pack "0")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.InvalidIdException $ InvalidId.MkInvalidId ByteString.empty))

    Test.it test "fails with an invalid timestamp" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (pure verifier)
            (Ascii.pack "i")
            (Ascii.pack "invalid")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.InvalidTimestampException . InvalidTimestamp.MkInvalidTimestamp $ Ascii.pack "invalid"))

    Test.it test "fails with an invalid signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (pure verifier)
            (Ascii.pack "i")
            (Ascii.pack "0")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,invalid")
      Test.assertEq test result (Left (SignetException.InvalidSignatureException . InvalidSignature.InvalidSymmetricSignature . InvalidSymmetricSignature.MkInvalidSymmetricSignature $ Ascii.pack "invalid"))

  Test.describe test "verifyWebhook" $ do
    Test.it test "succeeds with a valid signature" $ do
      now <- MonadIO.liftIO Time.getCurrentTime
      signer <- Either.throw . Signer.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      let message =
            Message.MkMessage
              { Message.id_ = Id.MkId $ Ascii.pack "i",
                Message.timestamp = Timestamp.MkTimestamp now,
                Message.payload = Payload.MkPayload $ Ascii.pack "Hello, world!"
              }
      let signature = Signer.sign signer message
      result <- Signet.verifyWebhook (pure verifier) message $ Signatures.MkSignatures [signature]
      Test.assertEq test result (verifier, signature)

    Test.it test "succeeds with a v2a signature" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "e"
      secretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      now <- MonadIO.liftIO Time.getCurrentTime
      let message =
            Message.MkMessage
              { Message.id_ = Id.MkId $ Ascii.pack "i",
                Message.timestamp = Timestamp.MkTimestamp now,
                Message.payload = Payload.MkPayload $ Ascii.pack "Hello, world!"
              }
      let signature = Signer.sign (Signer.AsymmetricV2 endpointId secretKey) message
      let verifier = Verifier.AsymmetricV2 endpointId publicKey
      result <- Signet.verifyWebhook (pure verifier) message $ Signatures.MkSignatures [signature]
      Test.assertEq test result (verifier, signature)

    Test.it test "fails with an expired timestamp" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      result <- Exception.try $ Signet.verifyWebhook (pure verifier) message signatures
      Test.assertEq test result (Left (SignetException.ToleranceException . ToleranceException.MkToleranceException $ Message.timestamp message))

    Test.it test "fails with a wrong signature" $ do
      now <- MonadIO.liftIO Time.getCurrentTime
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      let message =
            Message.MkMessage
              { Message.id_ = Id.MkId $ Ascii.pack "i",
                Message.timestamp = Timestamp.MkTimestamp now,
                Message.payload = Payload.MkPayload $ Ascii.pack "Hello, world!"
              }
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,0000000000000000000000000000000000000000000="
      result <- Exception.try $ Signet.verifyWebhook (pure verifier) message signatures
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException $ Message.id_ message))

  Test.describe test "verifyWebhookWith" $ do
    Test.it test "succeeds with a valid symmetric signature" $ do
      let tolerance = Tolerance.typical
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let byteString = Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let result = Signet.verifyWebhookWith tolerance now (pure verifier) message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right (verifier, signature))

    Test.it test "fails with an invalid timestamp" $ do
      let tolerance = Tolerance.typical
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.301.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      let result = Signet.verifyWebhookWith tolerance now (pure verifier) message signatures
      Test.assertEq test result (Left (SignetException.ToleranceException . ToleranceException.MkToleranceException $ Message.timestamp message))

    Test.it test "fails with an invalid symmetric signature" $ do
      let tolerance = Tolerance.typical
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,0000000000000000000000000000000000000000000="
      let result = Signet.verifyWebhookWith tolerance now (pure verifier) message signatures
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException $ Message.id_ message))

    Test.it test "succeeds with the Standard Webhooks example" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"
      message <- Either.throw . Message.parse $ Ascii.pack "msg_p5jXN8AQM9LWM0D4loKWxJek.1614265330.{\"test\": 2432232314}"
      let byteString = Ascii.pack "v1,g0hM9SsE+OTPJTGt/tmIKtSyZlE3uFJELVlNIOLJ1OE="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let now = Timestamp.unwrap $ Message.timestamp message
      let result = Signet.verifyWebhookWith Tolerance.typical now (pure verifier) message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right (verifier, signature))

    Test.it test "succeeds when only the second signature is valid" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,0000000000000000000000000000000000000000000= v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      let result = Signet.verifyWebhookWith Tolerance.typical now (pure verifier) message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Right (verifier, signature))

    Test.it test "succeeds when the timestamp is exactly the tolerance in the past" $ do
      let tolerance = Tolerance.typical
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let byteString = Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let now = Time.addUTCTime (Tolerance.unwrap tolerance) . Timestamp.unwrap $ Message.timestamp message
      let result = Signet.verifyWebhookWith tolerance now (pure verifier) message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right (verifier, signature))

    Test.it test "succeeds when the timestamp is exactly the tolerance in the future" $ do
      let tolerance = Tolerance.typical
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let byteString = Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let now = Time.addUTCTime (negate $ Tolerance.unwrap tolerance) . Timestamp.unwrap $ Message.timestamp message
      let result = Signet.verifyWebhookWith tolerance now (pure verifier) message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right (verifier, signature))

    Test.it test "succeeds with the Standard Webhooks example for v2a" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "ep_2fVZdC8Kx9TR4ZoCqHWt3NnLgRb"
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_uWKK13PfwqyOgrqT0OrWKcS2uVD7e89+oUKnkoPjx7w="
      message <- Either.throw . Message.parse $ Ascii.pack "msg_2KWPBgLlAfxdpx2AI54pPJ85f4W.1674087231.{\"type\":\"contact.created\",\"timestamp\":\"2022-11-03T20:26:10.344522Z\",\"data\":{\"id\":\"1f81eb52-5198-4599-803e-771906343485\"}}"
      let verifier = Verifier.AsymmetricV2 endpointId publicKey
      let byteString = Ascii.pack "v2a,kG9XaxZjAEpKB8KeQQb5G1Xp73YH5Rf5gxoWe7cg1kYMiyspdtZXe9w+dAwKeOurAwxfqmlOG/QR4m9s37DzAg=="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let now = Timestamp.unwrap $ Message.timestamp message
      let result = Signet.verifyWebhookWith Tolerance.typical now (pure verifier) message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right (verifier, signature))

    Test.it test "succeeds when the first verifier matches" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      matching <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      other <- Either.throw . Verifier.parse $ Ascii.pack "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"
      another <- Either.throw . Verifier.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      signer <- Either.throw . Signer.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let signature = Signer.sign signer message
      let verifiers = matching NonEmpty.:| [other, another]
      let result = Signet.verifyWebhookWith Tolerance.typical now verifiers message $ Signatures.MkSignatures [signature]
      Test.assertEq test result (Right (matching, signature))

    Test.it test "succeeds when the middle verifier matches" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      matching <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      other <- Either.throw . Verifier.parse $ Ascii.pack "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"
      another <- Either.throw . Verifier.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      signer <- Either.throw . Signer.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let signature = Signer.sign signer message
      let verifiers = other NonEmpty.:| [matching, another]
      let result = Signet.verifyWebhookWith Tolerance.typical now verifiers message $ Signatures.MkSignatures [signature]
      Test.assertEq test result (Right (matching, signature))

    Test.it test "succeeds when the last verifier matches" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      matching <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      other <- Either.throw . Verifier.parse $ Ascii.pack "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"
      another <- Either.throw . Verifier.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      signer <- Either.throw . Signer.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let signature = Signer.sign signer message
      let verifiers = other NonEmpty.:| [another, matching]
      let result = Signet.verifyWebhookWith Tolerance.typical now verifiers message $ Signatures.MkSignatures [signature]
      Test.assertEq test result (Right (matching, signature))

    Test.it test "fails when no verifiers match" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier1 <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      verifier2 <- Either.throw . Verifier.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      signer <- Either.throw . Signer.parse $ Ascii.pack "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let signatures = Signatures.MkSignatures [Signer.sign signer message]
      let result = Signet.verifyWebhookWith Tolerance.typical now (verifier1 NonEmpty.:| [verifier2]) message signatures
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException $ Message.id_ message))

    Test.it test "fails with an expired timestamp when a verifier matches" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier1 <- Either.throw . Verifier.parse $ Ascii.pack "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"
      verifier2 <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      signer <- Either.throw . Signer.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.301.Hello, world!"
      let signatures = Signatures.MkSignatures [Signer.sign signer message]
      let result = Signet.verifyWebhookWith Tolerance.typical now (verifier1 NonEmpty.:| [verifier2]) message signatures
      Test.assertEq test result (Left (SignetException.ToleranceException . ToleranceException.MkToleranceException $ Message.timestamp message))

    Test.it test "succeeds with any scheme when there is a verifier for each" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "e"
      secretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      secret <- Either.throw . Secret.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let v1Verifier = Verifier.Symmetric secret
      let v1aVerifier = Verifier.Asymmetric publicKey
      let v2aVerifier = Verifier.AsymmetricV2 endpointId publicKey
      let verifiers = v2aVerifier NonEmpty.:| [v1aVerifier, v1Verifier]
      let verify = Signet.verifyWebhookWith Tolerance.typical now verifiers message . Signatures.MkSignatures . pure
      let v1 = Signer.sign (Signer.Symmetric secret) message
      Test.assertEq test (verify v1) (Right (v1Verifier, v1))
      let v1a = Signer.sign (Signer.Asymmetric secretKey) message
      Test.assertEq test (verify v1a) (Right (v1aVerifier, v1a))
      let v2a = Signer.sign (Signer.AsymmetricV2 endpointId secretKey) message
      Test.assertEq test (verify v2a) (Right (v2aVerifier, v2a))

    Test.it test "returns the first matching verifier when many match" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "e"
      secretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      secret <- Either.throw . Secret.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let v1 = Signer.sign (Signer.Symmetric secret) message
      let v2a = Signer.sign (Signer.AsymmetricV2 endpointId secretKey) message
      let v1Verifier = Verifier.Symmetric secret
      let v2aVerifier = Verifier.AsymmetricV2 endpointId publicKey
      let verify verifiers = Signet.verifyWebhookWith Tolerance.typical now verifiers message $ Signatures.MkSignatures [v1, v2a]
      Test.assertEq test (verify $ v1Verifier NonEmpty.:| [v2aVerifier]) (Right (v1Verifier, v1))
      Test.assertEq test (verify $ v2aVerifier NonEmpty.:| [v1Verifier]) (Right (v2aVerifier, v2a))

    Test.it test "supports rotating v2a keys" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "e"
      oldSecretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      oldPublicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      newSecretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_4uKPjji/dhB8w6GW3YYDnIMYvXcdHrvH6lidTr4Z+EY="
      newPublicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_uWKK13PfwqyOgrqT0OrWKcS2uVD7e89+oUKnkoPjx7w="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let oldVerifier = Verifier.AsymmetricV2 endpointId oldPublicKey
      let newVerifier = Verifier.AsymmetricV2 endpointId newPublicKey
      let verifiers = newVerifier NonEmpty.:| [oldVerifier]
      let verify = Signet.verifyWebhookWith Tolerance.typical now verifiers message . Signatures.MkSignatures . pure
      let oldSignature = Signer.sign (Signer.AsymmetricV2 endpointId oldSecretKey) message
      Test.assertEq test (verify oldSignature) (Right (oldVerifier, oldSignature))
      let newSignature = Signer.sign (Signer.AsymmetricV2 endpointId newSecretKey) message
      Test.assertEq test (verify newSignature) (Right (newVerifier, newSignature))

    Test.it test "supports rotating symmetric secrets" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      oldSecret <- Either.throw . Secret.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      newSecret <- Either.throw . Secret.parse $ Ascii.pack "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let oldVerifier = Verifier.Symmetric oldSecret
      let newVerifier = Verifier.Symmetric newSecret
      let verifiers = newVerifier NonEmpty.:| [oldVerifier]
      let verify = Signet.verifyWebhookWith Tolerance.typical now verifiers message . Signatures.MkSignatures . pure
      let oldSignature = Signer.sign (Signer.Symmetric oldSecret) message
      Test.assertEq test (verify oldSignature) (Right (oldVerifier, oldSignature))
      let newSignature = Signer.sign (Signer.Symmetric newSecret) message
      Test.assertEq test (verify newSignature) (Right (newVerifier, newSignature))

    Test.it test "does not reveal the secret when showing the result" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      secret <- Either.throw . Secret.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      let result = Signet.verifyWebhookWith Tolerance.typical now (pure $ Verifier.Symmetric secret) message signatures
      Test.assertEq test (show $ fmap fst result) "Right (Symmetric (MkSecret <scrubbed-bytes>))"
