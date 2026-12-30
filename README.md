# Signet

Signet is a Haskell library for working with
[Standard Webhooks](https://www.standardwebhooks.com).

## Example

Use `verifyWebhookByteString` to verify an incoming webhook. It throws an
exception if the webhook isn't valid.

``` haskell
import qualified Data.ByteString as ByteString
import qualified Data.Maybe as Maybe
import qualified Network.HTTP.Types as Http
import qualified Signet

verifyRequest ::
  -- | The secret (@"whsec_..."@) or public key (@"whpk_..."@).
  ByteString.ByteString ->
  Http.RequestHeaders ->
  -- | The raw request body.
  ByteString.ByteString ->
  IO Signet.Signature
verifyRequest verifier headers body =
  Signet.verifyWebhookByteString
    verifier
    (header Signet.hWebhookId)
    (header Signet.hWebhookTimestamp)
    body
    (header Signet.hWebhookSignature)
  where
    header name = Maybe.fromMaybe ByteString.empty $ lookup name headers
```

Be sure to pass the raw request body, exactly as it was received. Parsing the
body as JSON and then serializing it again can change the bytes, which makes
verification fail.
