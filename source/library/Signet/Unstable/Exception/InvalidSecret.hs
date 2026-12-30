module Signet.Unstable.Exception.InvalidSecret where

import qualified Control.Monad.Catch as Exception

-- | This doesn't include the input, which may be a real secret with a small
-- mistake in it, like missing padding.
data InvalidSecret
  = MkInvalidSecret
  deriving (Eq, Show)

instance Exception.Exception InvalidSecret where
  displayException = const "invalid secret"
