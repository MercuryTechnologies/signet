module Signet.Unstable.Exception.InvalidPublicKey where

import qualified Control.Monad.Catch as Exception

-- | This doesn't include the input, which may be a secret key that was passed by
-- mistake.
data InvalidPublicKey
  = MkInvalidPublicKey
  deriving (Eq, Show)

instance Exception.Exception InvalidPublicKey where
  displayException = const "invalid public key"
