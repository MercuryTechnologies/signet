module Signet.Unstable.Type.VerifierTest where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString.Char8 as Ascii
import qualified Heck as Test
import qualified Signet.Unstable.Exception.InvalidVerifier as InvalidVerifier
import qualified Signet.Unstable.Exception.VerificationException as VerificationException
import qualified Signet.Unstable.Extra.Either as Either
import qualified Signet.Unstable.Type.AsymmetricSignature as AsymmetricSignature
import qualified Signet.Unstable.Type.EndpointId as EndpointId
import qualified Signet.Unstable.Type.Message as Message
import qualified Signet.Unstable.Type.PublicKey as PublicKey
import qualified Signet.Unstable.Type.Secret as Secret
import qualified Signet.Unstable.Type.SecretKey as SecretKey
import qualified Signet.Unstable.Type.Signature as Signature
import qualified Signet.Unstable.Type.Signatures as Signatures
import qualified Signet.Unstable.Type.Signer as Signer
import qualified Signet.Unstable.Type.SymmetricSignature as SymmetricSignature
import qualified Signet.Unstable.Type.Verifier as Verifier

spec :: (Exception.MonadThrow io, Monad tree) => Test.Test io tree -> tree ()
spec test = Test.describe test "Signet.Unstable.Type.Verifier" $ do
  Test.describe test "parse" $ do
    Test.it test "succeeds with a valid public key" $ do
      let byteString = Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      let actual = Verifier.parse byteString
      publicKey <- Either.throw $ PublicKey.parse byteString
      Test.assertEq test actual (Right (Verifier.Asymmetric publicKey))

    Test.it test "succeeds with a valid secret" $ do
      let byteString = Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      let actual = Verifier.parse byteString
      secret <- Either.throw $ Secret.parse byteString
      Test.assertEq test actual (Right (Verifier.Symmetric secret))

    Test.it test "fails with invalid input" $ do
      let byteString = Ascii.pack "invalid"
      let actual = Verifier.parse byteString
      Test.assertEq test actual (Left (InvalidVerifier.MkInvalidVerifier byteString))

    Test.it test "fails with an empty secret" $ do
      let byteString = Ascii.pack "whsec_"
      let actual = Verifier.parse byteString
      Test.assertEq test actual (Left (InvalidVerifier.MkInvalidVerifier byteString))

  Test.describe test "render" $ do
    Test.it test "works with a public key" $ do
      let byteString = Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      publicKey <- Either.throw . PublicKey.parse $ byteString
      Test.assertEq test (Verifier.render (Verifier.Asymmetric publicKey)) byteString

    Test.it test "works with a public key for v2a" $ do
      let byteString = Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "e"
      publicKey <- Either.throw . PublicKey.parse $ byteString
      Test.assertEq test (Verifier.render (Verifier.AsymmetricV2 endpointId publicKey)) byteString

    Test.it test "works with a secret" $ do
      let byteString = Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      secret <- Either.throw . Secret.parse $ byteString
      Test.assertEq test (Verifier.render (Verifier.Symmetric secret)) byteString

  Test.describe test "verify" $ do
    Test.it test "succeeds with a valid asymmetric signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1a,CV1O+PvrwXM42OMUX+tmm6bA3cS0tgLp0qo3YKuu0MGmBrsUhA0MHXF11HsEUJtPfTKs80WE7WUKVt9TueLDCQ=="
      let actual = Verifier.verify verifier message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse $ Ascii.pack "v1a,CV1O+PvrwXM42OMUX+tmm6bA3cS0tgLp0qo3YKuu0MGmBrsUhA0MHXF11HsEUJtPfTKs80WE7WUKVt9TueLDCQ==")
      Test.assertEq test actual (Right signature)

    Test.it test "fails with an invalid asymmetric signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1a,00000000000000000000000000000000000000000000000000000000000000000000000000000000000000=="
      let actual = Verifier.verify verifier message signatures
      Test.assertEq test actual (Left (VerificationException.MkVerificationException $ Message.id_ message))

    Test.it test "succeeds with the Standard Webhooks example for v2a" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "ep_2fVZdC8Kx9TR4ZoCqHWt3NnLgRb"
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_uWKK13PfwqyOgrqT0OrWKcS2uVD7e89+oUKnkoPjx7w="
      message <- Either.throw . Message.parse $ Ascii.pack "msg_2KWPBgLlAfxdpx2AI54pPJ85f4W.1674087231.{\"type\":\"contact.created\",\"timestamp\":\"2022-11-03T20:26:10.344522Z\",\"data\":{\"id\":\"1f81eb52-5198-4599-803e-771906343485\"}}"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v2a,kG9XaxZjAEpKB8KeQQb5G1Xp73YH5Rf5gxoWe7cg1kYMiyspdtZXe9w+dAwKeOurAwxfqmlOG/QR4m9s37DzAg=="
      let actual = Verifier.verify (Verifier.AsymmetricV2 endpointId publicKey) message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse $ Ascii.pack "v2a,kG9XaxZjAEpKB8KeQQb5G1Xp73YH5Rf5gxoWe7cg1kYMiyspdtZXe9w+dAwKeOurAwxfqmlOG/QR4m9s37DzAg==")
      Test.assertEq test actual (Right signature)

    Test.it test "succeeds with a malformed v2a signature before a valid one" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "ep_2fVZdC8Kx9TR4ZoCqHWt3NnLgRb"
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_uWKK13PfwqyOgrqT0OrWKcS2uVD7e89+oUKnkoPjx7w="
      message <- Either.throw . Message.parse $ Ascii.pack "msg_2KWPBgLlAfxdpx2AI54pPJ85f4W.1674087231.{\"type\":\"contact.created\",\"timestamp\":\"2022-11-03T20:26:10.344522Z\",\"data\":{\"id\":\"1f81eb52-5198-4599-803e-771906343485\"}}"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v2a,invalid v2a,kG9XaxZjAEpKB8KeQQb5G1Xp73YH5Rf5gxoWe7cg1kYMiyspdtZXe9w+dAwKeOurAwxfqmlOG/QR4m9s37DzAg=="
      let actual = Verifier.verify (Verifier.AsymmetricV2 endpointId publicKey) message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse $ Ascii.pack "v2a,kG9XaxZjAEpKB8KeQQb5G1Xp73YH5Rf5gxoWe7cg1kYMiyspdtZXe9w+dAwKeOurAwxfqmlOG/QR4m9s37DzAg==")
      Test.assertEq test actual (Right signature)

    Test.it test "fails with a different endpoint ID" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "ep_other"
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_uWKK13PfwqyOgrqT0OrWKcS2uVD7e89+oUKnkoPjx7w="
      message <- Either.throw . Message.parse $ Ascii.pack "msg_2KWPBgLlAfxdpx2AI54pPJ85f4W.1674087231.{\"type\":\"contact.created\",\"timestamp\":\"2022-11-03T20:26:10.344522Z\",\"data\":{\"id\":\"1f81eb52-5198-4599-803e-771906343485\"}}"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v2a,kG9XaxZjAEpKB8KeQQb5G1Xp73YH5Rf5gxoWe7cg1kYMiyspdtZXe9w+dAwKeOurAwxfqmlOG/QR4m9s37DzAg=="
      let actual = Verifier.verify (Verifier.AsymmetricV2 endpointId publicKey) message signatures
      Test.assertEq test actual (Left (VerificationException.MkVerificationException $ Message.id_ message))

    Test.it test "only accepts v1a signatures with a v1a verifier" $ do
      -- These are a matching pair of keys.
      secretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let asymmetricSignature = Signer.asymmetric secretKey message
      let verify = Verifier.verify (Verifier.Asymmetric publicKey) message . Signatures.MkSignatures . pure
      Test.assertEq test (verify $ Signature.Asymmetric asymmetricSignature) (Right $ Signature.Asymmetric asymmetricSignature)
      Test.assertEq test (verify $ Signature.AsymmetricV2 asymmetricSignature) (Left (VerificationException.MkVerificationException $ Message.id_ message))

    Test.it test "only accepts v2a signatures with a v2a verifier" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "e"
      -- These are a matching pair of keys.
      secretKey <- Either.throw . SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      let asymmetricSignature = Signer.asymmetricV2 endpointId secretKey message
      let verify = Verifier.verify (Verifier.AsymmetricV2 endpointId publicKey) message . Signatures.MkSignatures . pure
      Test.assertEq test (verify $ Signature.AsymmetricV2 asymmetricSignature) (Right $ Signature.AsymmetricV2 asymmetricSignature)
      Test.assertEq test (verify $ Signature.Asymmetric asymmetricSignature) (Left (VerificationException.MkVerificationException $ Message.id_ message))

    Test.it test "succeeds with a valid symmetric signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      let actual = Verifier.verify verifier message signatures
      signature <- Either.throw =<< Either.throw (Signature.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw=")
      Test.assertEq test actual (Right signature)

    Test.it test "fails with an invalid symmetric signature" $ do
      verifier <- Either.throw . Verifier.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,0000000000000000000000000000000000000000000="
      let actual = Verifier.verify verifier message signatures
      Test.assertEq test actual (Left (VerificationException.MkVerificationException $ Message.id_ message))

  Test.describe test "asymmetric" $ do
    Test.it test "succeeds with a valid signature" $ do
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1a,CV1O+PvrwXM42OMUX+tmm6bA3cS0tgLp0qo3YKuu0MGmBrsUhA0MHXF11HsEUJtPfTKs80WE7WUKVt9TueLDCQ=="
      let actual = Verifier.asymmetric publicKey message signatures
      asymmetricSignature <- Either.throw . AsymmetricSignature.parse $ Ascii.pack "CV1O+PvrwXM42OMUX+tmm6bA3cS0tgLp0qo3YKuu0MGmBrsUhA0MHXF11HsEUJtPfTKs80WE7WUKVt9TueLDCQ=="
      Test.assertEq test actual (Right asymmetricSignature)

    Test.it test "fails with an invalid signature" $ do
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1a,00000000000000000000000000000000000000000000000000000000000000000000000000000000000000=="
      let actual = Verifier.asymmetric publicKey message signatures
      Test.assertEq test actual (Left (VerificationException.MkVerificationException $ Message.id_ message))

  Test.describe test "asymmetricV2" $ do
    Test.it test "succeeds with a valid signature" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "ep_2fVZdC8Kx9TR4ZoCqHWt3NnLgRb"
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_uWKK13PfwqyOgrqT0OrWKcS2uVD7e89+oUKnkoPjx7w="
      message <- Either.throw . Message.parse $ Ascii.pack "msg_2KWPBgLlAfxdpx2AI54pPJ85f4W.1674087231.{\"type\":\"contact.created\",\"timestamp\":\"2022-11-03T20:26:10.344522Z\",\"data\":{\"id\":\"1f81eb52-5198-4599-803e-771906343485\"}}"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v2a,kG9XaxZjAEpKB8KeQQb5G1Xp73YH5Rf5gxoWe7cg1kYMiyspdtZXe9w+dAwKeOurAwxfqmlOG/QR4m9s37DzAg=="
      let actual = Verifier.asymmetricV2 endpointId publicKey message signatures
      asymmetricSignature <- Either.throw . AsymmetricSignature.parse $ Ascii.pack "kG9XaxZjAEpKB8KeQQb5G1Xp73YH5Rf5gxoWe7cg1kYMiyspdtZXe9w+dAwKeOurAwxfqmlOG/QR4m9s37DzAg=="
      Test.assertEq test actual (Right asymmetricSignature)

    Test.it test "fails with an invalid signature" $ do
      endpointId <- Either.throw . EndpointId.parse $ Ascii.pack "ep_2fVZdC8Kx9TR4ZoCqHWt3NnLgRb"
      publicKey <- Either.throw . PublicKey.parse $ Ascii.pack "whpk_uWKK13PfwqyOgrqT0OrWKcS2uVD7e89+oUKnkoPjx7w="
      message <- Either.throw . Message.parse $ Ascii.pack "msg_2KWPBgLlAfxdpx2AI54pPJ85f4W.1674087231.{\"type\":\"contact.created\",\"timestamp\":\"2022-11-03T20:26:10.344522Z\",\"data\":{\"id\":\"1f81eb52-5198-4599-803e-771906343485\"}}"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v2a,00000000000000000000000000000000000000000000000000000000000000000000000000000000000000=="
      let actual = Verifier.asymmetricV2 endpointId publicKey message signatures
      Test.assertEq test actual (Left (VerificationException.MkVerificationException $ Message.id_ message))

  Test.describe test "symmetric" $ do
    Test.it test "succeeds with a valid signature" $ do
      secret <- Either.throw . Secret.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      let actual = Verifier.symmetric secret message signatures
      symmetricSignature <- Either.throw . SymmetricSignature.parse $ Ascii.pack "IywpE5NXy+JdAScgR7j5Pt59GjmazD7iJuVsQoRZFyw="
      Test.assertEq test actual (Right symmetricSignature)

    Test.it test "fails with an invalid signature" $ do
      secret <- Either.throw . Secret.parse $ Ascii.pack "whsec_bXlzZWNyZXRrZXkxMjM0NQ=="
      message <- Either.throw . Message.parse $ Ascii.pack "i.0.Hello, world!"
      (_, signatures) <- Either.throw . Signatures.parse $ Ascii.pack "v1,0000000000000000000000000000000000000000000="
      let actual = Verifier.symmetric secret message signatures
      Test.assertEq test actual (Left (VerificationException.MkVerificationException $ Message.id_ message))
