module Signet.Unstable.Type.Signatures where

import qualified Data.ByteString as ByteString
import qualified Data.Either as Either
import qualified Data.Word as Word
import qualified Signet.Unstable.Exception.InvalidSignature as InvalidSignature
import qualified Signet.Unstable.Exception.UnknownSignature as UnknownSignature
import qualified Signet.Unstable.Type.Signature as Signature

newtype Signatures
  = MkSignatures [Signature.Signature]
  deriving (Eq, Show)

unwrap :: Signatures -> [Signature.Signature]
unwrap (MkSignatures signatures) = signatures

separator :: Word.Word8
separator = 0x20

-- | Parses a space separated list of signatures. Unknown signatures are returned
-- separately.
--
-- If at least one known signature is well formed, then malformed ones are
-- ignored. That way a malformed signature doesn't prevent another one from being
-- verified. If there are malformed signatures and no well formed ones, then this
-- fails with the first malformed one.
parse :: ByteString.ByteString -> Either InvalidSignature.InvalidSignature ([UnknownSignature.UnknownSignature], Signatures)
parse byteString =
  let (malformed, parsed) =
        Either.partitionEithers
          . fmap Signature.parse
          $ ByteString.split separator byteString
      (unknown, known) = Either.partitionEithers parsed
   in case malformed of
        invalidSignature : _ | null known -> Left invalidSignature
        _ -> Right (unknown, MkSignatures known)

render :: Signatures -> ByteString.ByteString
render =
  ByteString.intercalate (ByteString.singleton separator)
    . fmap Signature.render
    . unwrap
