module Signet.Unstable.Exception.InvalidSigner where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString as ByteString

newtype InvalidSigner
  = MkInvalidSigner ByteString.ByteString
  deriving (Eq)

-- This may be a real secret or secret key with a small mistake in it, like
-- missing padding. Hide the input so that it doesn't end up in logs.
instance Show InvalidSigner where
  showsPrec d _ = showParen (d > 10) $ showString "MkInvalidSigner \"<redacted>\""

instance Exception.Exception InvalidSigner where
  displayException = const "invalid signer"

unwrap :: InvalidSigner -> ByteString.ByteString
unwrap (MkInvalidSigner byteString) = byteString
