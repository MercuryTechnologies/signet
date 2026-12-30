module Signet.Unstable.Type.Verifier where

import qualified Crypto.PubKey.Ed25519 as Ed25519
import qualified Data.ByteString as ByteString
import qualified Data.List as List
import qualified Data.Maybe as Maybe
import qualified Signet.Unstable.Exception.InvalidVerifier as InvalidVerifier
import qualified Signet.Unstable.Exception.VerificationException as VerificationException
import qualified Signet.Unstable.Extra.Maybe as Maybe
import qualified Signet.Unstable.Type.AsymmetricSignature as AsymmetricSignature
import qualified Signet.Unstable.Type.EndpointId as EndpointId
import qualified Signet.Unstable.Type.Message as Message
import qualified Signet.Unstable.Type.PublicKey as PublicKey
import qualified Signet.Unstable.Type.Secret as Secret
import qualified Signet.Unstable.Type.Signature as Signature
import qualified Signet.Unstable.Type.Signatures as Signatures
import qualified Signet.Unstable.Type.Signer as Signer
import qualified Signet.Unstable.Type.SymmetricSignature as SymmetricSignature

data Verifier
  = -- | Only verifies @v1a@ signatures. Standard Webhooks deprecated this scheme
    -- in favor of @v2a@, which is 'AsymmetricV2'.
    Asymmetric PublicKey.PublicKey
  | -- | Only verifies @v2a@ signatures, and only for one endpoint.
    AsymmetricV2 EndpointId.EndpointId PublicKey.PublicKey
  | -- | Only verifies @v1@ signatures.
    Symmetric Secret.Secret
  deriving (Eq, Show)

-- | Public keys look the same for @v1a@ and @v2a@. This always treats them as
-- @v1a@. For @v2a@, use 'AsymmetricV2'.
parse :: ByteString.ByteString -> Either InvalidVerifier.InvalidVerifier Verifier
parse byteString = case PublicKey.parse byteString of
  Right publicKey -> Right $ Asymmetric publicKey
  Left _ -> case Secret.parse byteString of
    Right secret -> Right $ Symmetric secret
    Left _ -> Left $ InvalidVerifier.MkInvalidVerifier byteString

-- | There's no standard way to render an endpoint ID along with a key, so this
-- only renders the key for 'AsymmetricV2'. Parsing that gives an 'Asymmetric'
-- verifier, which uses @v1a@ instead of @v2a@.
render :: Verifier -> ByteString.ByteString
render verifier = case verifier of
  Asymmetric publicKey -> PublicKey.render publicKey
  AsymmetricV2 _ publicKey -> PublicKey.render publicKey
  Symmetric secret -> Secret.render secret

verify ::
  Verifier ->
  Message.Message ->
  Signatures.Signatures ->
  Either VerificationException.VerificationException Signature.Signature
verify verifier message =
  case verifier of
    Asymmetric publicKey -> fmap Signature.Asymmetric . asymmetric publicKey message
    AsymmetricV2 endpointId publicKey -> fmap Signature.AsymmetricV2 . asymmetricV2 endpointId publicKey message
    Symmetric secret -> fmap Signature.Symmetric . symmetric secret message

asymmetric ::
  PublicKey.PublicKey ->
  Message.Message ->
  Signatures.Signatures ->
  Either VerificationException.VerificationException AsymmetricSignature.AsymmetricSignature
asymmetric publicKey message =
  let toAsymmetric signature = case signature of
        Signature.Asymmetric asymmetricSignature -> Just asymmetricSignature
        Signature.AsymmetricV2 _ -> Nothing
        Signature.Symmetric _ -> Nothing
      pk = PublicKey.unwrap publicKey
      bs = Message.render message
   in Maybe.note (VerificationException.MkVerificationException $ Message.id_ message)
        . List.find (Ed25519.verify pk bs . AsymmetricSignature.unwrap)
        . Maybe.mapMaybe toAsymmetric
        . Signatures.unwrap

asymmetricV2 ::
  EndpointId.EndpointId ->
  PublicKey.PublicKey ->
  Message.Message ->
  Signatures.Signatures ->
  Either VerificationException.VerificationException AsymmetricSignature.AsymmetricSignature
asymmetricV2 endpointId publicKey message =
  let toAsymmetricV2 signature = case signature of
        Signature.Asymmetric _ -> Nothing
        Signature.AsymmetricV2 asymmetricSignature -> Just asymmetricSignature
        Signature.Symmetric _ -> Nothing
      pk = PublicKey.unwrap publicKey
      digest = Message.hashForEndpoint endpointId message
   in Maybe.note (VerificationException.MkVerificationException $ Message.id_ message)
        . List.find (Ed25519.verify pk digest . AsymmetricSignature.unwrap)
        . Maybe.mapMaybe toAsymmetricV2
        . Signatures.unwrap

symmetric ::
  Secret.Secret ->
  Message.Message ->
  Signatures.Signatures ->
  Either VerificationException.VerificationException SymmetricSignature.SymmetricSignature
symmetric secret message =
  let toSymmetric signature = case signature of
        Signature.Asymmetric _ -> Nothing
        Signature.AsymmetricV2 _ -> Nothing
        Signature.Symmetric symmetricSignature -> Just symmetricSignature
      expected = Signer.symmetric secret message
   in Maybe.note (VerificationException.MkVerificationException $ Message.id_ message)
        . List.find (expected ==)
        . Maybe.mapMaybe toSymmetric
        . Signatures.unwrap
