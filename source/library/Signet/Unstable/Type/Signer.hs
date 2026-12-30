module Signet.Unstable.Type.Signer where

import qualified Crypto.MAC.HMAC as Hmac
import qualified Crypto.PubKey.Ed25519 as Ed25519
import qualified Data.ByteString as ByteString
import qualified Signet.Unstable.Exception.InvalidSigner as InvalidSigner
import qualified Signet.Unstable.Type.AsymmetricSignature as AsymmetricSignature
import qualified Signet.Unstable.Type.EndpointId as EndpointId
import qualified Signet.Unstable.Type.Message as Message
import qualified Signet.Unstable.Type.Secret as Secret
import qualified Signet.Unstable.Type.SecretKey as SecretKey
import qualified Signet.Unstable.Type.Signature as Signature
import qualified Signet.Unstable.Type.SymmetricSignature as SymmetricSignature

data Signer
  = -- | Signs with the @v1a@ scheme. Standard Webhooks deprecated this in favor
    -- of @v2a@, which is 'AsymmetricV2'.
    Asymmetric SecretKey.SecretKey
  | -- | Signs with the @v2a@ scheme, for one endpoint.
    AsymmetricV2 EndpointId.EndpointId SecretKey.SecretKey
  | -- | Signs with the @v1@ scheme.
    Symmetric Secret.Secret
  deriving (Eq, Show)

-- | Secret keys look the same for @v1a@ and @v2a@. This always treats them as
-- @v1a@. For @v2a@, use 'AsymmetricV2'.
parse :: ByteString.ByteString -> Either InvalidSigner.InvalidSigner Signer
parse byteString = case SecretKey.parse byteString of
  Right secretKey -> Right $ Asymmetric secretKey
  Left _ -> case Secret.parse byteString of
    Right secret -> Right $ Symmetric secret
    Left _ -> Left $ InvalidSigner.MkInvalidSigner byteString

-- | There's no standard way to render an endpoint ID along with a key, so this
-- only renders the key for 'AsymmetricV2'. Parsing that gives an 'Asymmetric'
-- signer, which uses @v1a@ instead of @v2a@.
render :: Signer -> ByteString.ByteString
render signer = case signer of
  Asymmetric secretKey -> SecretKey.render secretKey
  AsymmetricV2 _ secretKey -> SecretKey.render secretKey
  Symmetric secret -> Secret.render secret

sign :: Signer -> Message.Message -> Signature.Signature
sign signer = case signer of
  Asymmetric secretKey -> Signature.Asymmetric . asymmetric secretKey
  AsymmetricV2 endpointId secretKey -> Signature.AsymmetricV2 . asymmetricV2 endpointId secretKey
  Symmetric secret -> Signature.Symmetric . symmetric secret

asymmetric :: SecretKey.SecretKey -> Message.Message -> AsymmetricSignature.AsymmetricSignature
asymmetric secretKey =
  let sk = SecretKey.unwrap secretKey
      pk = Ed25519.toPublic sk
   in AsymmetricSignature.MkAsymmetricSignature
        . Ed25519.sign sk pk
        . Message.render

asymmetricV2 :: EndpointId.EndpointId -> SecretKey.SecretKey -> Message.Message -> AsymmetricSignature.AsymmetricSignature
asymmetricV2 endpointId secretKey =
  let sk = SecretKey.unwrap secretKey
      pk = Ed25519.toPublic sk
   in AsymmetricSignature.MkAsymmetricSignature
        . Ed25519.sign sk pk
        . Message.hashForEndpoint endpointId

symmetric :: Secret.Secret -> Message.Message -> SymmetricSignature.SymmetricSignature
symmetric secret =
  SymmetricSignature.MkSymmetricSignature
    . Hmac.hmacGetDigest
    . Hmac.hmac (Secret.unwrap secret)
    . Message.render
