module Signet.Unstable.Exception.InvalidVerifier where

import qualified Control.Monad.Catch as Exception

-- | This doesn't include the input, which may be a real secret with a small
-- mistake in it, like missing padding. It could also be a public key, but
-- there's no way to tell which one was intended.
data InvalidVerifier
  = MkInvalidVerifier
  deriving (Eq, Show)

instance Exception.Exception InvalidVerifier where
  displayException = const "invalid verifier"
