module Signet.Unstable.Exception.InvalidEndpointId where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString as ByteString

newtype InvalidEndpointId
  = MkInvalidEndpointId ByteString.ByteString
  deriving (Eq, Show)

instance Exception.Exception InvalidEndpointId where
  displayException = mappend "invalid endpoint ID: " . show . unwrap

unwrap :: InvalidEndpointId -> ByteString.ByteString
unwrap (MkInvalidEndpointId byteString) = byteString
