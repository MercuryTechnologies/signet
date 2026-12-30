module Signet.Unstable.Type.EndpointId where

import qualified Control.Monad as Monad
import qualified Data.ByteString as ByteString
import qualified Signet.Unstable.Exception.InvalidEndpointId as InvalidEndpointId
import qualified Signet.Unstable.Type.Id as Id

-- | Identifies the endpoint that a webhook is sent to. It's part of what gets
-- signed by the @v2a@ scheme, which keeps a webhook for one endpoint from being
-- replayed to another endpoint that trusts the same key.
--
-- This must be the value that the producer gave you along with their public
-- key. It isn't sent with the webhook. Never take it from the request, since
-- that would defeat its purpose.
newtype EndpointId
  = MkEndpointId ByteString.ByteString
  deriving (Eq, Show)

unwrap :: EndpointId -> ByteString.ByteString
unwrap (MkEndpointId byteString) = byteString

-- | Fails if the input is empty or contains 'Id.separator'.
parse :: ByteString.ByteString -> Either InvalidEndpointId.InvalidEndpointId EndpointId
parse byteString = do
  Monad.when (ByteString.null byteString || ByteString.elem Id.separator byteString)
    . Left
    $ InvalidEndpointId.MkInvalidEndpointId byteString
  Right $ MkEndpointId byteString

render :: EndpointId -> ByteString.ByteString
render = unwrap
