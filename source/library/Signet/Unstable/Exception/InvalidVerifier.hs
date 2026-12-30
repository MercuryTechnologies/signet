module Signet.Unstable.Exception.InvalidVerifier where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString as ByteString

newtype InvalidVerifier
  = MkInvalidVerifier ByteString.ByteString
  deriving (Eq)

-- This may be a real secret with a small mistake in it, like missing padding.
-- Hide the input so that it doesn't end up in logs. It could also be a public
-- key, but there's no way to tell which one was intended.
instance Show InvalidVerifier where
  showsPrec d _ = showParen (d > 10) $ showString "MkInvalidVerifier \"<redacted>\""

instance Exception.Exception InvalidVerifier where
  displayException = const "invalid verifier"

unwrap :: InvalidVerifier -> ByteString.ByteString
unwrap (MkInvalidVerifier byteString) = byteString
