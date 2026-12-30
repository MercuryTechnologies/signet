module Signet.Unstable.Exception.SignetException where

import qualified Control.Monad.Catch as Exception
import qualified Signet.Unstable.Exception.InvalidId as InvalidId
import qualified Signet.Unstable.Exception.InvalidSignature as InvalidSignature
import qualified Signet.Unstable.Exception.InvalidTimestamp as InvalidTimestamp
import qualified Signet.Unstable.Exception.InvalidVerifier as InvalidVerifier
import qualified Signet.Unstable.Exception.ToleranceException as ToleranceException
import qualified Signet.Unstable.Exception.VerificationException as VerificationException

data SignetException
  = InvalidIdException InvalidId.InvalidId
  | InvalidSignatureException InvalidSignature.InvalidSignature
  | InvalidTimestampException InvalidTimestamp.InvalidTimestamp
  | InvalidVerifierException InvalidVerifier.InvalidVerifier
  | ToleranceException ToleranceException.ToleranceException
  | VerificationException VerificationException.VerificationException
  deriving (Eq, Show)

instance Exception.Exception SignetException where
  displayException signetException =
    "failed to verify webhook: " <> case signetException of
      InvalidIdException invalidId ->
        Exception.displayException invalidId
      InvalidSignatureException invalidSignature ->
        Exception.displayException invalidSignature
      InvalidTimestampException invalidTimestamp ->
        Exception.displayException invalidTimestamp
      InvalidVerifierException invalidVerifier ->
        Exception.displayException invalidVerifier
      ToleranceException toleranceException ->
        Exception.displayException toleranceException
      VerificationException verificationException ->
        Exception.displayException verificationException
