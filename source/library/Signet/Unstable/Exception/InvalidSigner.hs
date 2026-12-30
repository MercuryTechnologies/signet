module Signet.Unstable.Exception.InvalidSigner where

import qualified Control.Monad.Catch as Exception

-- | This doesn't include the input, which may be a real secret or secret key
-- with a small mistake in it, like missing padding.
data InvalidSigner
  = MkInvalidSigner
  deriving (Eq, Show)

instance Exception.Exception InvalidSigner where
  displayException = const "invalid signer"
