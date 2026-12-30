module PropertyTest where

import qualified Control.Exception as Exception
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Char8 as Ascii
import qualified Signet.Unstable.Exception.VerificationException as VerificationException
import qualified Signet.Unstable.Type.EndpointId as EndpointId
import qualified Signet.Unstable.Type.Id as Id
import qualified Signet.Unstable.Type.Message as Message
import qualified Signet.Unstable.Type.Payload as Payload
import qualified Signet.Unstable.Type.PublicKey as PublicKey
import qualified Signet.Unstable.Type.Secret as Secret
import qualified Signet.Unstable.Type.SecretKey as SecretKey
import qualified Signet.Unstable.Type.Signature as Signature
import qualified Signet.Unstable.Type.Signatures as Signatures
import qualified Signet.Unstable.Type.Signer as Signer
import qualified Signet.Unstable.Type.Timestamp as Timestamp
import qualified Signet.Unstable.Type.Verifier as Verifier
import qualified Test.Tasty as Tasty
import qualified Test.Tasty.QuickCheck as QuickCheck

testTree :: Tasty.TestTree
testTree =
  Tasty.testGroup
    "properties"
    [ Tasty.testGroup
        "round trip through parse and render"
        [ roundTrip "Id" genId Id.parse Id.render,
          roundTrip "EndpointId" genEndpointId EndpointId.parse EndpointId.render,
          roundTrip "Timestamp" genTimestamp Timestamp.parse Timestamp.render,
          roundTrip "Message" genRawMessage Message.parse Message.render,
          roundTrip "Secret" genRawSecret Secret.parse Secret.render,
          roundTrip "SecretKey" genSecretKey SecretKey.parse SecretKey.render,
          roundTrip "PublicKey" genPublicKey PublicKey.parse PublicKey.render,
          roundTrip "Signatures" genSignatures Signatures.parse (Signatures.render . snd)
        ],
      Tasty.testGroup
        "sign and verify"
        [ QuickCheck.testProperty "succeeds with a symmetric signature" symmetricSucceeds,
          QuickCheck.testProperty "succeeds with an asymmetric signature" asymmetricSucceeds,
          QuickCheck.testProperty "succeeds with a v2a signature" asymmetricV2Succeeds,
          QuickCheck.testProperty "fails with a different payload" differentPayloadFails,
          QuickCheck.testProperty "succeeds with other signatures in the header" otherSignaturesSucceeds
        ]
    ]

-- | Checks that parsing something and then rendering it returns the input.
roundTrip ::
  (Eq e, Show e) =>
  Tasty.TestName ->
  QuickCheck.Gen ByteString.ByteString ->
  (ByteString.ByteString -> Either e a) ->
  (a -> ByteString.ByteString) ->
  Tasty.TestTree
roundTrip name gen parse render =
  QuickCheck.testProperty name . QuickCheck.forAll gen $ \byteString ->
    fmap render (parse byteString) QuickCheck.=== Right byteString

symmetricSucceeds :: QuickCheck.Property
symmetricSucceeds =
  QuickCheck.forAll genRawSecret $ \rawSecret ->
    QuickCheck.forAll genMessage $ \message -> do
      let secret = parseOrThrow Secret.parse rawSecret
      let signature = Signer.sign (Signer.Symmetric secret) message
      let actual = Verifier.verify (Verifier.Symmetric secret) message (Signatures.MkSignatures [signature])
      actual QuickCheck.=== Right signature

asymmetricSucceeds :: QuickCheck.Property
asymmetricSucceeds =
  QuickCheck.forAll genMessage $ \message -> do
    -- These are a matching pair of keys.
    let signer = parseOrThrow Signer.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
    let verifier = parseOrThrow Verifier.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
    let signature = Signer.sign signer message
    let actual = Verifier.verify verifier message (Signatures.MkSignatures [signature])
    actual QuickCheck.=== Right signature

asymmetricV2Succeeds :: QuickCheck.Property
asymmetricV2Succeeds =
  QuickCheck.forAll genEndpointId $ \rawEndpointId ->
    QuickCheck.forAll genMessage $ \message -> do
      let endpointId = parseOrThrow EndpointId.parse rawEndpointId
      -- These are a matching pair of keys.
      let secretKey = parseOrThrow SecretKey.parse $ Ascii.pack "whsk_QUJDREVGR0hJSktMTU5PUFFSU1RVVldYWVowMTIzNDU="
      let publicKey = parseOrThrow PublicKey.parse $ Ascii.pack "whpk_wuzPrKxPfWpJSsXgyg/MEoMGvjs5SjDO4ad6X4ZYqqg="
      let signature = Signer.sign (Signer.AsymmetricV2 endpointId secretKey) message
      let actual = Verifier.verify (Verifier.AsymmetricV2 endpointId publicKey) message (Signatures.MkSignatures [signature])
      actual QuickCheck.=== Right signature

differentPayloadFails :: QuickCheck.Property
differentPayloadFails =
  QuickCheck.forAll genRawSecret $ \rawSecret ->
    QuickCheck.forAll genMessage $ \message ->
      QuickCheck.forAll (Payload.MkPayload <$> genByteString) $ \payload -> do
        let secret = parseOrThrow Secret.parse rawSecret
        let signature = Signer.sign (Signer.Symmetric secret) message
        let actual = Verifier.verify (Verifier.Symmetric secret) message {Message.payload = payload} (Signatures.MkSignatures [signature])
        payload /= Message.payload message QuickCheck.==> actual QuickCheck.=== Left (VerificationException.MkVerificationException $ Message.id_ message)

-- | Unknown and malformed signatures shouldn't prevent a valid one from being
-- verified, no matter where they are.
otherSignaturesSucceeds :: QuickCheck.Property
otherSignaturesSucceeds =
  QuickCheck.forAll genRawSecret $ \rawSecret ->
    QuickCheck.forAll genMessage $ \message ->
      QuickCheck.forAll (QuickCheck.listOf genOtherSignature) $ \before ->
        QuickCheck.forAll (QuickCheck.listOf genOtherSignature) $ \after -> do
          let secret = parseOrThrow Secret.parse rawSecret
          let signature = Signer.sign (Signer.Symmetric secret) message
          let header = joinSignatures $ before <> [Signature.render signature] <> after
          let actual = Verifier.verify (Verifier.Symmetric secret) message . snd <$> Signatures.parse header
          actual QuickCheck.=== Right (Right signature)

genByteString :: QuickCheck.Gen ByteString.ByteString
genByteString = ByteString.pack <$> QuickCheck.arbitrary

genId :: QuickCheck.Gen ByteString.ByteString
genId = QuickCheck.suchThat (ByteString.filter (/= Id.separator) <$> genByteString) $ not . ByteString.null

genEndpointId :: QuickCheck.Gen ByteString.ByteString
genEndpointId = genId

-- | Generates timestamps from 1970 through 9999.
genTimestamp :: QuickCheck.Gen ByteString.ByteString
genTimestamp = Ascii.pack . show <$> QuickCheck.chooseInteger (0, 253402300799)

genRawMessage :: QuickCheck.Gen ByteString.ByteString
genRawMessage =
  ByteString.intercalate (ByteString.singleton Id.separator)
    <$> sequenceA [genId, genTimestamp, genByteString]

genMessage :: QuickCheck.Gen Message.Message
genMessage = parseOrThrow Message.parse <$> genRawMessage

genRawSecret :: QuickCheck.Gen ByteString.ByteString
genRawSecret = do
  size <- QuickCheck.chooseInt (1, 64)
  mappend Secret.prefix <$> genBase64 size

genSecretKey :: QuickCheck.Gen ByteString.ByteString
genSecretKey = mappend SecretKey.prefix <$> genBase64 32

genPublicKey :: QuickCheck.Gen ByteString.ByteString
genPublicKey = mappend PublicKey.prefix <$> genBase64 32

genSignatures :: QuickCheck.Gen ByteString.ByteString
genSignatures = joinSignatures <$> QuickCheck.listOf genSignature

genSignature :: QuickCheck.Gen ByteString.ByteString
genSignature =
  QuickCheck.oneof
    [ mappend (Ascii.pack "v1,") <$> genBase64 32,
      mappend (Ascii.pack "v1a,") <$> genBase64 64,
      mappend (Ascii.pack "v2a,") <$> genBase64 64
    ]

-- | Generates signatures that are almost always unknown or malformed.
genOtherSignature :: QuickCheck.Gen ByteString.ByteString
genOtherSignature = do
  prefix <- QuickCheck.elements ["", "v1,", "v1a,", "v2a,"]
  mappend (Ascii.pack prefix) . ByteString.filter (/= Signatures.separator) <$> genByteString

-- | Generates the Base64 encoding of the given number of bytes. There's only one
-- way to encode any bytes, so the unused bits before the padding must be zero.
genBase64 :: Int -> QuickCheck.Gen ByteString.ByteString
genBase64 size = do
  let (groups, extra) = quotRem size 3
  let symbol = QuickCheck.elements $ ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "+/"
  start <- QuickCheck.vectorOf (4 * groups) symbol
  end <- sequenceA $ case extra of
    0 -> []
    1 -> [symbol, QuickCheck.elements "AQgw", pure '=', pure '=']
    _ -> [symbol, symbol, QuickCheck.elements "AEIMQUYcgkosw048", pure '=']
  pure . Ascii.pack $ start <> end

joinSignatures :: [ByteString.ByteString] -> ByteString.ByteString
joinSignatures = ByteString.intercalate $ ByteString.singleton Signatures.separator

-- | For inputs that are known to be valid.
parseOrThrow :: (Exception.Exception e) => (ByteString.ByteString -> Either e a) -> ByteString.ByteString -> a
parseOrThrow parse = either Exception.throw id . parse
