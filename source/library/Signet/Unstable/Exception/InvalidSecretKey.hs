module Signet.Unstable.Exception.InvalidSecretKey where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString as ByteString

newtype InvalidSecretKey
  = MkInvalidSecretKey ByteString.ByteString
  deriving (Eq)

-- This may be a real secret key with a small mistake in it, like missing
-- padding. Hide the input so that it doesn't end up in logs.
instance Show InvalidSecretKey where
  showsPrec d _ = showParen (d > 10) $ showString "MkInvalidSecretKey \"<redacted>\""

instance Exception.Exception InvalidSecretKey where
  displayException = const "invalid secret key"

unwrap :: InvalidSecretKey -> ByteString.ByteString
unwrap (MkInvalidSecretKey byteString) = byteString
