module Signet.UnstableTest where

import qualified Control.Monad.Catch as Exception
import qualified Control.Monad.IO.Class as MonadIO
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Ascii
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Time as Time
import qualified Heck as Test
import qualified Signet.Unstable as Signet
import qualified Signet.Unstable.Exception.InvalidId as InvalidId
import qualified Signet.Unstable.Exception.InvalidSignature as InvalidSignature
import qualified Signet.Unstable.Exception.InvalidSymmetricSignature as InvalidSymmetricSignature
import qualified Signet.Unstable.Exception.InvalidTimestamp as InvalidTimestamp
import qualified Signet.Unstable.Exception.InvalidVerifier as InvalidVerifier
import qualified Signet.Unstable.Exception.SignetException as SignetException
import qualified Signet.Unstable.Exception.ToleranceException as ToleranceException
import qualified Signet.Unstable.Exception.VerificationException as VerificationException
import qualified Signet.Unstable.Extra.Either as Either
import qualified Signet.Unstable.Type.Id as Id
import qualified Signet.Unstable.Type.Message as Message
import qualified Signet.Unstable.Type.Payload as Payload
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
          (Text.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
          (Text.pack "i")
          (Text.decodeUtf8 . Timestamp.render $ Timestamp.MkTimestamp now)
          (Text.pack "Hello, world!")
          (Text.decodeUtf8 $ Signature.render signature)
      Test.assertEq test result signature

    Test.it test "fails with an expired timestamp" $ do
      timestamp <- Either.throw . Timestamp.parse $ Ascii.pack "0"
      result <-
        Exception.try $
          Signet.verifyWebhookText
            (Text.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
            (Text.pack "i")
            (Text.pack "0")
            (Text.pack "Hello, world!")
            (Text.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.ToleranceException $ ToleranceException.MkToleranceException timestamp))

    Test.it test "fails with a wrong signature" $ do
      now <- MonadIO.liftIO Time.getCurrentTime
      result <-
        Exception.try $
          Signet.verifyWebhookText
            (Text.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
            (Text.pack "i")
            (Text.decodeUtf8 . Timestamp.render $ Timestamp.MkTimestamp now)
            (Text.pack "Hello, world!")
            (Text.pack "v1,0000000000000000000000000000000000000000000=")
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException . Id.MkId $ Ascii.pack "i"))

  Test.describe test "verifyWebhookByteString" $ do
    Test.it test "succeeds with a valid signature" $ do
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
          (Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
          (Ascii.pack "i")
          (Timestamp.render $ Timestamp.MkTimestamp now)
          (Ascii.pack "Hello, world!")
          (Signature.render signature)
      Test.assertEq test result signature

    Test.it test "fails with an expired timestamp" $ do
      timestamp <- Either.throw . Timestamp.parse $ Ascii.pack "0"
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
            (Ascii.pack "i")
            (Ascii.pack "0")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.ToleranceException $ ToleranceException.MkToleranceException timestamp))

    Test.it test "fails with a wrong signature" $ do
      now <- MonadIO.liftIO Time.getCurrentTime
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
            (Ascii.pack "i")
            (Timestamp.render $ Timestamp.MkTimestamp now)
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,0000000000000000000000000000000000000000000=")
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException . Id.MkId $ Ascii.pack "i"))

    Test.it test "fails with an invalid verifier" $ do
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (Ascii.pack "invalid")
            (Ascii.pack "i")
            (Ascii.pack "0")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.InvalidVerifierException . InvalidVerifier.MkInvalidVerifier $ Ascii.pack "invalid"))

    Test.it test "fails with an invalid ID" $ do
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
            (Ascii.pack "invalid.id")
            (Ascii.pack "0")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.InvalidIdException . InvalidId.MkInvalidId $ Ascii.pack "invalid.id"))

    Test.it test "fails with an empty ID" $ do
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
            ByteString.empty
            (Ascii.pack "0")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.InvalidIdException $ InvalidId.MkInvalidId ByteString.empty))

    Test.it test "fails with an invalid timestamp" $ do
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
            (Ascii.pack "i")
            (Ascii.pack "invalid")
            (Ascii.pack "Hello, world!")
            (Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Left (SignetException.InvalidTimestampException . InvalidTimestamp.MkInvalidTimestamp $ Ascii.pack "invalid"))

    Test.it test "fails with an invalid signature" $ do
      result <-
        Exception.try $
          Signet.verifyWebhookByteString
            (Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ==")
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
      result <- Signet.verifyWebhook verifier message $ Signatures.MkSignatures [signature]
      Test.assertEq test result signature

    Test.it test "fails with an expired timestamp" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      result <- Exception.try $ Signet.verifyWebhook verifier message signatures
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
      result <- Exception.try $ Signet.verifyWebhook verifier message signatures
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException $ Message.id_ message))

  Test.describe test "verifyWebhookWith" $ do
    Test.it test "succeeds with a valid symmetric signature" $ do
      let tolerance = Tolerance.typical
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let byteString = Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let result = Signet.verifyWebhookWith tolerance now verifier message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right signature)

    Test.it test "fails with an invalid timestamp" $ do
      let tolerance = Tolerance.typical
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.301.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      let result = Signet.verifyWebhookWith tolerance now verifier message signatures
      Test.assertEq test result (Left (SignetException.ToleranceException . ToleranceException.MkToleranceException $ Message.timestamp message))

    Test.it test "fails with an invalid symmetric signature" $ do
      let tolerance = Tolerance.typical
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,0000000000000000000000000000000000000000000="
      let result = Signet.verifyWebhookWith tolerance now verifier message signatures
      Test.assertEq test result (Left (SignetException.VerificationException . VerificationException.MkVerificationException $ Message.id_ message))

    Test.it test "succeeds with the Standard Webhooks example" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_MfKQ9r8GKYqrTwjUPD8ILPZIo2LaLaSw"
      message <- Either.throw . Message.parse $ Ascii.pack "msg_p5jXN8AQM9LWM0D4loKWxJek.1614265330.{\"test\": 2432232314}"
      let byteString = Ascii.pack "v1,g0hM9SsE+OTPJTGt/tmIKtSyZlE3uFJELVlNIOLJ1OE="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let now = Timestamp.unwrap $ Message.timestamp message
      let result = Signet.verifyWebhookWith Tolerance.typical now verifier message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right signature)

    Test.it test "succeeds when only the second signature is valid" $ do
      let now = Time.UTCTime (Time.fromGregorian 1970 1 1) 0
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,0000000000000000000000000000000000000000000= v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      let result = Signet.verifyWebhookWith Tolerance.typical now verifier message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test result (Right signature)

    Test.it test "succeeds when the timestamp is exactly the tolerance in the past" $ do
      let tolerance = Tolerance.typical
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let byteString = Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let now = Time.addUTCTime (Tolerance.unwrap tolerance) . Timestamp.unwrap $ Message.timestamp message
      let result = Signet.verifyWebhookWith tolerance now verifier message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right signature)

    Test.it test "succeeds when the timestamp is exactly the tolerance in the future" $ do
      let tolerance = Tolerance.typical
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let byteString = Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      (_, signatures) <- Either.throw $ Signatures.parse byteString
      let now = Time.addUTCTime (negate $ Tolerance.unwrap tolerance) . Timestamp.unwrap $ Message.timestamp message
      let result = Signet.verifyWebhookWith tolerance now verifier message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse byteString)
      Test.assertEq test result (Right signature)
