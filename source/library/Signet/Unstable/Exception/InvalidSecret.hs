module Signet.Unstable.Exception.InvalidSecret where

import qualified Control.Monad.Catch as Exception
import qualified Data.ByteString as ByteString

newtype InvalidSecret
  = MkInvalidSecret ByteString.ByteString
  deriving (Eq)

-- This may be a real secret with a small mistake in it, like missing padding.
-- Hide the input so that it doesn't end up in logs.
instance Show InvalidSecret where
  showsPrec d _ = showParen (d > 10) $ showString "MkInvalidSecret \"<redacted>\""

instance Exception.Exception InvalidSecret where
  displayException = const "invalid secret"

unwrap :: InvalidSecret -> ByteString.ByteString
unwrap (MkInvalidSecret byteString) = byteString
