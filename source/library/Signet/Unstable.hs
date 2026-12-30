{-# LANGUAGE PatternSynonyms #-}

module Signet.Unstable where

import qualified Control.Monad.Catch as Exception
import qualified Control.Monad.IO.Class as MonadIO
import qualified Data.Bifunctor as Bifunctor
import qualified Data.ByteString as ByteString
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Semigroup as Semigroup
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import qualified Data.Time as Time
import qualified Signet.Unstable.Exception.InvalidEndpointId as InvalidEndpointId
import qualified Signet.Unstable.Exception.InvalidId as InvalidId
import qualified Signet.Unstable.Exception.InvalidMessage as InvalidMessage
import qualified Signet.Unstable.Exception.InvalidPublicKey as InvalidPublicKey
import qualified Signet.Unstable.Exception.InvalidSecretKey as InvalidSecretKey
import qualified Signet.Unstable.Exception.InvalidSignature as InvalidSignature
import qualified Signet.Unstable.Exception.InvalidSigner as InvalidSigner
import qualified Signet.Unstable.Exception.InvalidTimestamp as InvalidTimestamp
import qualified Signet.Unstable.Exception.InvalidVerifier as InvalidVerifier
import qualified Signet.Unstable.Exception.SignetException as SignetException
import qualified Signet.Unstable.Exception.UnknownSignature as UnknownSignature
import qualified Signet.Unstable.Extra.Either as Either
import qualified Signet.Unstable.Type.AsymmetricSignature as AsymmetricSignature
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
import qualified Signet.Unstable.Type.SymmetricSignature as SymmetricSignature
import qualified Signet.Unstable.Type.Timestamp as Timestamp
import qualified Signet.Unstable.Type.Tolerance as Tolerance
import qualified Signet.Unstable.Type.Verifier as Verifier

-- | Verifies a webhook with 'Text.Text' values. This is a wrapper around
-- 'verifyWebhookByteString' that assumes all values are encoded as UTF-8.
--
-- The webhook is valid if any of the verifiers match any of the signatures, so
-- you must trust every one of them for the endpoint that received the webhook.
-- Don't pool keys from unrelated endpoints or tenants. This function doesn't
-- know which endpoint received the webhook. In particular, an
-- 'AsymmetricV2Verifier' only checks against its own endpoint ID, which may be
-- for a different endpoint. It's up to you to select the right verifiers from
-- trusted configuration.
--
-- Use 'pure' if you only have one verifier. Use more than one to rotate keys or
-- to move from one scheme to another. For example, this accepts both @v2a@ and
-- an older scheme for the same endpoint:
--
-- > getVerifiers :: IO (NonEmpty Verifier)
-- > getVerifiers = do
-- >   -- For v2a. The producer gives you both of these.
-- >   endpointId <- either throwIO pure $ parseEndpointId "ep_..."
-- >   publicKey <- either throwIO pure $ parsePublicKey "whpk_..."
-- >   let newVerifier = AsymmetricV2Verifier endpointId publicKey
-- >   -- For v1 ("whsec_...") or v1a ("whpk_...").
-- >   oldVerifier <- either throwIO pure $ parseVerifier "whsec_..."
-- >   pure $ newVerifier :| [oldVerifier]
--
-- It's best to do that once when your program starts. That way you find out
-- about an invalid key right away instead of when you receive a webhook.
--
-- This returns the first verifier that matched along with the signature that it
-- matched. When rotating keys, use that to check that nothing needs the old key
-- before you remove it. For that to work, put the new key before the old one,
-- because webhooks may be signed with both.
--
-- Throws a 'SignetException.SignetException' if any of the other arguments
-- can't be parsed or if the webhook is invalid.
verifyWebhookText ::
  (MonadIO.MonadIO m, Exception.MonadThrow m) =>
  -- | The 'Verifier.Verifier's to try, in order. Use 'parseVerifier' for @v1@
  -- and @v1a@, or 'AsymmetricV2Verifier' for @v2a@.
  NonEmpty.NonEmpty Verifier.Verifier ->
  -- | The webhook's unique 'Id.Id'. Typically this will come from the
  -- 'Signet.Unstable.Extra.Http.hWebhookId' header and look like @"msg_..."@.
  Text.Text ->
  -- | The webhook's 'Timestamp.Timestamp'. This is an integer number of
  -- seconds since the Unix epoch. Typically this will come from the
  -- 'Signet.Unstable.Extra.Http.hWebhookTimestamp' header. For example
  -- @"981173106"@ for @2001-02-03T04:05:06Z@.
  Text.Text ->
  -- | The webhook's raw 'Payload.Payload'. Typically this will be a JSON
  -- object like @{"event_type":"ping",...}@.
  Text.Text ->
  -- | The webhook's 'Signatures.Signatures'. Typically this will come from the
  -- 'Signet.Unstable.Extra.Http.hWebhookSignature' header and look like
  -- @"v1,..."@, @"v1a,..."@, or @"v2a,..."@.
  Text.Text ->
  m (Verifier.Verifier, Signature.Signature)
verifyWebhookText verifiers i t p s =
  verifyWebhookByteString
    verifiers
    (Text.encodeUtf8 i)
    (Text.encodeUtf8 t)
    (Text.encodeUtf8 p)
    (Text.encodeUtf8 s)

-- | Verifies a webhook with 'ByteString.ByteString' values. This is a
-- wrapper around 'verifyWebhook'. See 'verifyWebhookText' for a description of
-- the arguments and an example of how to build the verifiers.
--
-- You must trust every verifier for the endpoint that received the webhook. See
-- 'verifyWebhookText' for details.
--
-- Throws a 'SignetException.SignetException' if any of the other arguments
-- can't be parsed or if the webhook is invalid.
verifyWebhookByteString ::
  (MonadIO.MonadIO m, Exception.MonadThrow m) =>
  -- | 'Verifier.Verifier's
  NonEmpty.NonEmpty Verifier.Verifier ->
  -- | 'Id.Id'
  ByteString.ByteString ->
  -- | 'Timestamp.Timestamp'
  ByteString.ByteString ->
  -- | 'Payload.Payload'
  ByteString.ByteString ->
  -- | 'Signatures.Signatures'
  ByteString.ByteString ->
  m (Verifier.Verifier, Signature.Signature)
verifyWebhookByteString verifiers i t p s = do
  id_ <- Either.throw . Bifunctor.first SignetException.InvalidIdException $ parseId i
  timestamp <- Either.throw . Bifunctor.first SignetException.InvalidTimestampException $ parseTimestamp t
  let payload = Payload.MkPayload p
  let message =
        Message.MkMessage
          { Message.id_ = id_,
            Message.timestamp = timestamp,
            Message.payload = payload
          }
  (_, signatures) <- Either.throw . Bifunctor.first SignetException.InvalidSignatureException $ parseSignatures s
  verifyWebhook verifiers message signatures

-- | Verifies a webhook. This is a wrapper around 'verifyWebhookWith' that uses
-- 'typicalTolerance' and the current time.
--
-- You must trust every verifier for the endpoint that received the webhook. See
-- 'verifyWebhookText' for details and an example of how to build the verifiers.
--
-- Throws a 'SignetException.SignetException' if the webhook is invalid.
verifyWebhook ::
  (MonadIO.MonadIO m, Exception.MonadThrow m) =>
  NonEmpty.NonEmpty Verifier.Verifier ->
  Message.Message ->
  Signatures.Signatures ->
  m (Verifier.Verifier, Signature.Signature)
verifyWebhook verifiers message signatures = do
  now <- MonadIO.liftIO Time.getCurrentTime
  Either.throw $ verifyWebhookWith typicalTolerance now verifiers message signatures

-- | Verifies a webhook. This is the lowest-level function that gives you the
-- most control. If you're looking for something that's easier to use and
-- assumes some reasonable defaults, consider 'verifyWebhook'.
--
-- This tries the verifiers in order. It returns the first one that matched along
-- with the signature that it matched.
--
-- You must trust every verifier for the endpoint that received the webhook. See
-- 'verifyWebhookText' for details and an example of how to build the verifiers.
verifyWebhookWith ::
  -- | Often 'typicalTolerance'.
  Tolerance.Tolerance ->
  -- | Usually 'Time.getCurrentTime'.
  Time.UTCTime ->
  -- | See 'parseVerifier'. Or 'AsymmetricV2Verifier' for @v2a@.
  NonEmpty.NonEmpty Verifier.Verifier ->
  -- | See 'parseMessage'. Or 'Message.MkMessage' along with 'parseId',
  -- 'parseTimestamp', and 'Payload.MkPayload'.
  Message.Message ->
  -- | See 'parseSignatures'.
  Signatures.Signatures ->
  Either SignetException.SignetException (Verifier.Verifier, Signature.Signature)
verifyWebhookWith tolerance now verifiers message signatures = do
  Bifunctor.first SignetException.ToleranceException
    . Tolerance.check tolerance now
    $ Message.timestamp message
  Bifunctor.first SignetException.VerificationException
    . Semigroup.sconcat
    $ fmap (\verifier -> (,) verifier <$> Verifier.verify verifier message signatures) verifiers

-- | Alias for 'Tolerance.typical'.
typicalTolerance :: Tolerance.Tolerance
typicalTolerance = Tolerance.typical

-- | Alias for 'Verifier.parse'. This handles @"whsec_..."@ for @v1@ and
-- @"whpk_..."@ for @v1a@. Public keys for @v2a@ look the same as those for
-- @v1a@, so for @v2a@ use 'AsymmetricV2Verifier' instead.
parseVerifier :: ByteString.ByteString -> Either InvalidVerifier.InvalidVerifier Verifier.Verifier
parseVerifier = Verifier.parse

-- | Alias for 'EndpointId.parse'.
parseEndpointId :: ByteString.ByteString -> Either InvalidEndpointId.InvalidEndpointId EndpointId.EndpointId
parseEndpointId = EndpointId.parse

-- | Alias for 'PublicKey.parse'.
parsePublicKey :: ByteString.ByteString -> Either InvalidPublicKey.InvalidPublicKey PublicKey.PublicKey
parsePublicKey = PublicKey.parse

-- | Alias for 'SecretKey.parse'.
parseSecretKey :: ByteString.ByteString -> Either InvalidSecretKey.InvalidSecretKey SecretKey.SecretKey
parseSecretKey = SecretKey.parse

-- | Alias for 'Id.parse'.
parseId :: ByteString.ByteString -> Either InvalidId.InvalidId Id.Id
parseId = Id.parse

-- | Alias for 'Id.render'.
renderId :: Id.Id -> ByteString.ByteString
renderId = Id.render

-- | Alias for 'Timestamp.parse'.
parseTimestamp :: ByteString.ByteString -> Either InvalidTimestamp.InvalidTimestamp Timestamp.Timestamp
parseTimestamp = Timestamp.parse

-- | Alias for 'Timestamp.render'.
renderTimestamp :: Timestamp.Timestamp -> ByteString.ByteString
renderTimestamp = Timestamp.render

-- | Alias for 'Message.parse'.
parseMessage :: ByteString.ByteString -> Either InvalidMessage.InvalidMessage Message.Message
parseMessage = Message.parse

-- | Alias for 'Signatures.parse'. Malformed signatures are ignored as long as at
-- least one known signature is well formed. Otherwise this fails with the first
-- malformed one.
parseSignatures ::
  ByteString.ByteString ->
  Either InvalidSignature.InvalidSignature ([UnknownSignature.UnknownSignature], Signatures.Signatures)
parseSignatures = Signatures.parse

-- | Alias for 'Signatures.render'.
renderSignatures :: Signatures.Signatures -> ByteString.ByteString
renderSignatures = Signatures.render

-- | Alias for 'Verifier.Asymmetric'. This is for @v1a@, which Standard Webhooks
-- deprecated in favor of @v2a@. See 'AsymmetricV2Verifier'.
pattern AsymmetricVerifier :: PublicKey.PublicKey -> Verifier.Verifier
pattern AsymmetricVerifier publicKey = Verifier.Asymmetric publicKey

-- | Alias for 'Verifier.AsymmetricV2'. This is for @v2a@. See 'parseEndpointId'
-- and 'parsePublicKey'.
pattern AsymmetricV2Verifier :: EndpointId.EndpointId -> PublicKey.PublicKey -> Verifier.Verifier
pattern AsymmetricV2Verifier endpointId publicKey = Verifier.AsymmetricV2 endpointId publicKey

-- | Alias for 'Verifier.Symmetric'. This is for @v1@.
pattern SymmetricVerifier :: Secret.Secret -> Verifier.Verifier
pattern SymmetricVerifier secret = Verifier.Symmetric secret

{-# COMPLETE AsymmetricVerifier, AsymmetricV2Verifier, SymmetricVerifier #-}

-- | Alias for 'Signer.sign'.
signWebhook :: Signer.Signer -> Message.Message -> Signature.Signature
signWebhook = Signer.sign

-- | Alias for 'Signer.parse'. This handles @"whsec_..."@ for @v1@ and
-- @"whsk_..."@ for @v1a@. Secret keys for @v2a@ look the same as those for
-- @v1a@, so for @v2a@ use 'AsymmetricV2Signer' instead.
parseSigner :: ByteString.ByteString -> Either InvalidSigner.InvalidSigner Signer.Signer
parseSigner = Signer.parse

-- | Alias for 'Signer.Asymmetric'. This is for @v1a@, which Standard Webhooks
-- deprecated in favor of @v2a@. See 'AsymmetricV2Signer'.
pattern AsymmetricSigner :: SecretKey.SecretKey -> Signer.Signer
pattern AsymmetricSigner secretKey = Signer.Asymmetric secretKey

-- | Alias for 'Signer.AsymmetricV2'. This is for @v2a@. See 'parseEndpointId'
-- and 'parseSecretKey'.
pattern AsymmetricV2Signer :: EndpointId.EndpointId -> SecretKey.SecretKey -> Signer.Signer
pattern AsymmetricV2Signer endpointId secretKey = Signer.AsymmetricV2 endpointId secretKey

-- | Alias for 'Signer.Symmetric'. This is for @v1@.
pattern SymmetricSigner :: Secret.Secret -> Signer.Signer
pattern SymmetricSigner secret = Signer.Symmetric secret

{-# COMPLETE AsymmetricSigner, AsymmetricV2Signer, SymmetricSigner #-}

-- | Alias for 'Signature.Asymmetric'. This is for @v1a@, which Standard Webhooks
-- deprecated in favor of @v2a@. See 'AsymmetricV2Signature'.
pattern AsymmetricSignature :: AsymmetricSignature.AsymmetricSignature -> Signature.Signature
pattern AsymmetricSignature asymmetricSignature = Signature.Asymmetric asymmetricSignature

-- | Alias for 'Signature.AsymmetricV2'. This is for @v2a@.
pattern AsymmetricV2Signature :: AsymmetricSignature.AsymmetricSignature -> Signature.Signature
pattern AsymmetricV2Signature asymmetricSignature = Signature.AsymmetricV2 asymmetricSignature

-- | Alias for 'Signature.Symmetric'. This is for @v1@.
pattern SymmetricSignature :: SymmetricSignature.SymmetricSignature -> Signature.Signature
pattern SymmetricSignature symmetricSignature = Signature.Symmetric symmetricSignature

{-# COMPLETE AsymmetricSignature, AsymmetricV2Signature, SymmetricSignature #-}

-- | Alias for 'Signature.render'.
renderSignature :: Signature.Signature -> ByteString.ByteString
renderSignature = Signature.render
