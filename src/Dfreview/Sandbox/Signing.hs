-- | The test host's signature over its result: Ed25519 over one exact JSON
-- text, whose keys a review takes its run records from. A result that
-- another plan was made for, or that no listed key signed, is refused.
module Dfreview.Sandbox.Signing
  ( planDigest
  , signResult
  , acceptResult
  , keyIdOf
  ) where

import Data.Aeson (decodeStrict')
import Data.Base64.Types qualified as B64
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as B64
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Crypto.Error (eitherCryptoError)
import Crypto.PubKey.Ed25519 qualified as Ed
import Dfreview.Config (HostKey (..))
import Data.ByteArray qualified as BA

import Dfreview.Json (canonicalJson, digestOfJson, sha256Hex)
import Data.Aeson (ToJSON (..))
import Dfreview.Types.Sandbox (Plan (..), SandboxResult (..), Signature (..), Signed (..))

-- | What a signature is made over: the fixed context, so a key that signs
-- results signs nothing else by mistake.
context :: ByteString
context = "dfreview.sandbox-result/1\0"

-- | The digest of a plan, which the result names, so a result made for
-- another review or another attempt is not taken for this one.
planDigest :: Plan -> Text
planDigest = digestOfJson

-- | The result as the exact JSON text that gets signed: its canonical
-- encoding, which is what a reader gets the digest of.
resultJson :: SandboxResult -> ByteString
resultJson = canonicalJson . toJSON

-- | The result as the exact text that gets signed.
payloadText :: SandboxResult -> Text
payloadText = TE.decodeUtf8 . resultJson

-- | Sign a result with the host's Ed25519 secret key (32 bytes); without a
-- key the result is unsigned.
signResult :: Maybe ByteString -> SandboxResult -> Signed
signResult Nothing result = Signed {signedPayload = payloadText result, signedSignature = Nothing}
signResult (Just secret) result =
  case eitherCryptoError (Ed.secretKey secret) of
    Right key ->
      Signed
        { signedPayload = payloadText result
        , signedSignature =
            Just
              Signature
                { signatureKey = keyIdOf (BA.convert (Ed.toPublic key) :: ByteString)
                , signatureValue = b64Of (BA.convert (Ed.sign key (Ed.toPublic key) (context <> resultJson result)) :: ByteString)
                }
        }
    Left _ -> Signed {signedPayload = payloadText result, signedSignature = Nothing}

-- | The result, when a listed key signed it for this plan. An unsigned one
-- is taken only when allowed.
acceptResult :: [HostKey] -> Bool -> Plan -> Signed -> Either Text SandboxResult
acceptResult keys allowUnsigned plan signed = do
  result <- decoded
  case signedSignature signed of
    Nothing
      | allowUnsigned -> checkPlan plan result
      | otherwise -> Left "the test host did not sign it, and an unsigned result is not taken"
    Just signature -> case matchingKey signature of
      Nothing ->
        Left ("it is signed with the key " <> signatureKey signature <> ", which config/test-host.json does not list")
      Just key
        | verifies key signature -> checkPlan plan result
        | otherwise -> Left ("its signature does not verify with the key " <> hostKeyId key)
  where
    payload = TE.encodeUtf8 (signedPayload signed)
    decoded = case decodeStrict' payload of
      Just result -> Right result
      Nothing -> Left "the result of the test environment is not the JSON text of a result"
    matchingKey signature = case [k | k <- keys, hostKeyId k == signatureKey signature] of
      (key : _) -> Just key
      [] -> Nothing
    verifies key signature = case (publicKeyOf key, signatureOf signature) of
      (Right public, Right sig) -> Ed.verify public (context <> payload) sig
      _ -> False
    publicKeyOf = eitherCryptoError . Ed.publicKey . publicBytes
    signatureOf = eitherCryptoError . Ed.signature . b64Bytes . signatureValue

-- | The result must name the plan it was made for, and the review it ran.
checkPlan :: Plan -> SandboxResult -> Either Text SandboxResult
checkPlan plan result
  | resultPlanSha256 result /= planDigest plan = Left "it was made for another plan of the review"
  | resultIssue result /= planIssue plan || resultRun result /= planRun plan =
      Left "it was made for another review"
  | otherwise = Right result

-- | The id of a public key: the first 16 hex characters of the sha256 of
-- its 32 raw bytes.
keyIdOf :: ByteString -> Text
keyIdOf = T.take 16 . sha256Hex

-- | The public key's 32 bytes, from its base64 text.
publicBytes :: HostKey -> ByteString
publicBytes key = b64Bytes (hostKeyPublicKey key)

-- | The bytes of one base64 text; empty when the text is not base64, which
-- the key or signature check then refuses.
b64Bytes :: Text -> ByteString
b64Bytes text = case B64.decodeBase64Untyped (TE.encodeUtf8 text) of
  Right bytes -> bytes
  Left _ -> BS.empty

-- | The base64 of one byte string, unpadded of its line breaks.
b64Of :: ByteString -> Text
b64Of bytes = T.strip (B64.extractBase64 (B64.encodeBase64 bytes))
