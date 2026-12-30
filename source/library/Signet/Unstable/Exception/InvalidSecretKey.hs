module Signet.Unstable.Exception.InvalidSecretKey where

import qualified Control.Monad.Catch as Exception

-- | This doesn't include the input, which may be a real secret key with a small
-- mistake in it, like missing padding.
data InvalidSecretKey
  = MkInvalidSecretKey
  deriving (Eq, Show)

instance Exception.Exception InvalidSecretKey where
  displayException = const "invalid secret key"
