-- | The token that comes with a plan for the test host: a GitHub Actions
-- OIDC token of the Fund's sandbox job. The RS256 signature is checked
-- against GitHub's published keys, and every claim the host relies on
-- against a fixed value. The audience names the sha256 of the plan's body,
-- so one token is good for one plan.
module Dfreview.Host.Oidc
  ( -- * What a token must name
    Expected (..)

    -- * GitHub's signing keys
  , Jwk (..)
  , jwkKey
  , jwksOf
  , fetchJwks
  , JwksCache
  , newJwksCache
  , cachedJwks

    -- * Checking a token
  , planAudience
  , Claims (..)
  , verifyToken
  ) where

import Control.Monad (unless, when)
import Crypto.Hash (SHA256 (..))
import Crypto.Number.Serialize (os2ip)
import Crypto.PubKey.RSA (PublicKey (..))
import Crypto.PubKey.RSA.PKCS15 (verify)
import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', withObject, (.:), (.:?))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base64.URL (decodeBase64UnpaddedUntyped)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List (find)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, diffUTCTime)
import Dfreview.Http (Http (..), Response (..), httpGet)

-- | How far the host's clock and GitHub's may differ, in seconds.
skew :: NominalDiffTime
skew = 60

-- | How long a fetched set of keys is kept.
cacheHours :: NominalDiffTime
cacheHours = 3600

-- | What a token must name, from the host's settings and the plan it came
-- with. The audience, the run and the attempt change per plan; the rest
-- never.
data Expected = Expected
  { expectedIssuer :: Text
  -- ^ GitHub's token issuer, or an enterprise's own issuer under it.
  , expectedAudience :: Text
  -- ^ The host's audience; a token's audience is 'planAudience' of it and
  -- the sha256 of the plan's body.
  , expectedPlanSha256 :: Text
  -- ^ The sha256 of the plan's body that came with the token.
  , expectedRepository :: Text
  , expectedRepositoryId :: Text
  , expectedOwnerId :: Text
  , expectedRun :: Int
  , expectedAttempt :: Int
  }
  deriving stock (Eq, Show)

-- | The audience of a plan's token: the host's audience and the sha256 of
-- the plan's body.
planAudience :: Text -> Text -> Text
planAudience audience bodySha256 = audience <> "/plan/sha256:" <> bodySha256

-- | One RSA signing key of GitHub's key set.
data Jwk = Jwk
  { jwkKid :: Text
  , jwkN :: Integer
  -- ^ The modulus, from its base64url bytes.
  , jwkE :: Integer
  -- ^ The public exponent, from its base64url bytes.
  }
  deriving stock (Eq, Show)

-- | The modulus or exponent of a key, from its base64url text.
rsaModulus :: Text -> Text -> Parser Integer
rsaModulus name text = case base64urlInt ("the key set's " <> name <> " is not base64url") text of
  Left problem -> fail (T.unpack problem)
  Right n -> pure n

-- | The integer a base64url text holds.
base64urlInt :: Text -> Text -> Either Text Integer
base64urlInt why text = do
  bytes <- b64urlDecode why text
  pure (os2ip bytes)

-- | The bytes of a base64url text, with the reason it is not one.
b64urlDecode :: Text -> Text -> Either Text ByteString
b64urlDecode why text
  | T.any (`elem` ("+/" :: String)) text = Left (why <> ": it has a character of the other base64 alphabet")
  | otherwise = case decodeBase64UnpaddedUntyped (TE.encodeUtf8 text) of
      Left _ -> Left why
      Right bytes -> Right bytes

instance FromJSON Jwk where
  parseJSON = withObject "a key of GitHub's key set" $ \o -> do
    kty <- o .: "kty" :: Parser Text
    kid <- o .: "kid" :: Parser Text
    n <- o .:? "n"
    e <- o .:? "e"
    use <- o .:? "use" :: Parser (Maybe Text)
    alg <- o .:? "alg" :: Parser (Maybe Text)
    case (kty, n, e) of
      ("RSA", Just nText, Just eText)
        | isNothing use || use == Just "sig"
        , isNothing alg || alg == Just "RS256" ->
            do
              modulus <- rsaModulus "n" nText
              exponent' <- rsaModulus "e" eText
              pure Jwk{jwkKid = kid, jwkN = modulus, jwkE = exponent'}
      _ -> fail "the key set member is not an RSA signing key with kid, n and e"

-- | The keys of GitHub's key set that the host checks tokens with.
jwksOf :: ByteString -> Either Text [Jwk]
jwksOf = either (Left . T.pack) pure . eitherDecodeStrict'

-- | GitHub's RSA signing keys, from @\<issuer\>\/.well-known\/jwks@.
fetchJwks :: Http -> Text -> IO (Either Text [Jwk])
fetchJwks http issuer = do
  outcome <- httpGet http (issuer <> "/.well-known/jwks")
  pure $ case outcome of
    Left problem -> Left ("GitHub's keys could not be read: " <> problem)
    Right response
      | responseStatus response /= 200 ->
          Left ("GitHub's key set answered " <> T.pack (show (responseStatus response)))
      | otherwise -> jwksOf (responseBody response)

-- | GitHub's keys, fetched again no more than once an hour. When a fetch
-- fails, the host keeps the keys it has until the hour is over.
data JwksCache = JwksCache
  { cacheHttp :: Http
  , cacheIssuer :: Text
  , cacheRef :: IORef (Maybe (UTCTime, [Jwk]))
  }

-- | An empty cache of an issuer's signing keys.
newJwksCache :: Http -> Text -> IO JwksCache
newJwksCache http issuer = do
  ref <- newIORef Nothing
  pure JwksCache{cacheHttp = http, cacheIssuer = issuer, cacheRef = ref}

-- | The keys GitHub publishes, from the cache when it holds a set younger
-- than an hour.
cachedJwks :: JwksCache -> UTCTime -> IO (Either Text [Jwk])
cachedJwks cache now = do
  held <- readIORef (cacheRef cache)
  case held of
    Just (fetchedAt, keys) | diffUTCTime now fetchedAt < cacheHours -> pure (Right keys)
    _ -> do
      fresh <- fetchJwks (cacheHttp cache) (cacheIssuer cache)
      either (const (pure fresh)) (\keys -> writeIORef (cacheRef cache) (Just (now, keys)) >> pure fresh) fresh

-- | The RSA public key a 'Jwk' names.
jwkKey :: Jwk -> PublicKey
jwkKey jwk =
  PublicKey
    { public_size = bytes (jwkN jwk)
    , public_n = jwkN jwk
    , public_e = jwkE jwk
    }
  where
    bytes n = (bitLength n + 7) `div` 8
    bitLength n = length (takeWhile (> 0) (iterate (`div` 2) n))

-- | What the host keeps of a token that passed.
data Claims = Claims
  { claimsAudience :: Text
  , claimsSubject :: Text
  , claimsSha :: Text
  -- ^ The commit the run's workflow file was at.
  , claimsRunId :: Text
  , claimsRunAttempt :: Text
  }
  deriving stock (Eq, Show)

-- | One base64url part of a token, decoded, and the token itself.
data Token = Token
  { tokenHead :: ByteString
  , tokenBody :: ByteString
  , tokenSigningInput :: ByteString
  , tokenSignature :: ByteString
  }

-- | A token's three parts, or why it is not a JWT.
jwtParts :: Text -> Either Text Token
jwtParts token
  | T.length token > 16384 = Left "the token is too long"
  | otherwise = case T.splitOn "." token of
      [headPart, bodyPart, signaturePart] -> do
        bytes <- b64url "the token's header is not base64url" headPart
        payload <- b64url "the token's payload is not base64url" bodyPart
        signature <- b64url "the token's signature is not base64url" signaturePart
        if BS.null bytes || BS.null payload || BS.null signature
          then Left "the token has an empty part"
          else
            Right
              Token
                { tokenHead = bytes
                , tokenBody = payload
                , tokenSigningInput = TE.encodeUtf8 (headPart <> "." <> bodyPart)
                , tokenSignature = signature
                }
      _ -> Left "the token is not a JWT: three base64url parts"
  where
    b64url why = b64urlDecode why

-- | One JSON object of a token.
tokenPart :: Text -> ByteString -> Either Text Value
tokenPart what bytes = do
  decoded <-
    either (const (Left ("the token's " <> what <> " is not UTF-8"))) Right (TE.decodeUtf8' bytes)
  case eitherDecodeStrict' (TE.encodeUtf8 decoded) of
    Left _ -> Left ("the token's " <> what <> " is not a JSON object")
    Right value -> Right value

-- | One string member of a token's header or payload.
stringField :: Value -> Text -> Either Text Text
stringField value name = case value of
  Object fields -> case KeyMap.lookup (Key.fromText name) fields of
    Just (String text) -> Right text
    _ -> Left ("the token's " <> name <> " is not a string")
  _ -> Left "the token's payload is not a JSON object"

-- | A number member of a token's payload, as seconds since the epoch.
timeField :: Value -> Text -> Either Text Double
timeField value name = case value of
  Object fields -> case KeyMap.lookup (Key.fromText name) fields of
    Just (Number n) -> Right (realToFrac n)
    _ -> Left ("the token's " <> name <> " is not a time")
  _ -> Left "the token's payload is not a JSON object"

-- | A token the host does not accept, with the reason.
refuse :: Text -> Either Text a
refuse = Left

-- | Checks a token's signature and every claim that does not depend on the
-- plan's body, against the keys GitHub publishes and what the host and the
-- plan require. The caller has read the body only from a request whose
-- token passed this, so a good audience binds the token to this plan.
verifyToken :: Expected -> [Jwk] -> UTCTime -> Text -> Either Text Claims
verifyToken x keys now token = do
  parts <- jwtParts token
  header <- tokenPart "header" (tokenHead parts)
  alg <- stringField header "alg"
  when (alg /= "RS256") $ refuse "the token is signed with another algorithm; only RS256 is accepted"
  let hasCrit = case header of
        Object fields -> KeyMap.member (Key.fromText "crit") fields
        _ -> False
  when hasCrit $ refuse "the token has critical header parameters"
  kid <- stringField header "kid"
  key <- case find ((== kid) . jwkKid) keys of
    Nothing -> refuse "the token's signing key is not in GitHub's key set"
    Just k -> Right k
  let good = verify (Just SHA256) (jwkKey key) (tokenSigningInput parts) (tokenSignature parts)
  unless good $ refuse "the token's signature does not verify"
  payload <- tokenPart "payload" (tokenBody parts)
  checkClaims x now payload

-- | The audience the token must name: the host's, with this body's digest.
audienceCheck :: Expected -> Text -> Either Text ()
audienceCheck x aud =
  if aud == planAudience (expectedAudience x) (expectedPlanSha256 x)
    then Right ()
    else refuse "the token's audience is not this plan's"

-- | The claims of a token whose signature passed.
checkClaims :: Expected -> UTCTime -> Value -> Either Text Claims
checkClaims x now payload = do
  iss <- stringField payload "iss"
  when (iss /= expectedIssuer x) $ refuse ("the token's issuer is not " <> expectedIssuer x)
  aud <- stringField payload "aud"
  audienceCheck x aud
  expiry <- timeField payload "exp"
  when (diffUTCTime now (secondsIn expiry) >= skew) $ refuse "the token has expired"
  when (hasMember payload "nbf") $ do
    notBefore <- timeField payload "nbf"
    when (diffUTCTime (secondsIn notBefore) now >= skew) $ refuse "the token is not valid yet"
  repository <- stringField payload "repository"
  when (repository /= expectedRepository x) $ refuse "the token is not of the Fund's repository"
  repositoryId <- stringField payload "repository_id"
  when (repositoryId /= expectedRepositoryId x) $ refuse "the token's repository id is not the Fund repository's"
  ownerId <- stringField payload "repository_owner_id"
  when (ownerId /= expectedOwnerId x) $ refuse "the token's repository owner id is not the Fund's"
  ref <- stringField payload "ref"
  when (ref /= "refs/heads/main") $ refuse "the token's ref is not refs/heads/main"
  environment <- stringField payload "environment"
  when (environment /= "dfreview-sandbox") $ refuse "the token's environment is not dfreview-sandbox"
  eventName <- stringField payload "event_name"
  when (eventName /= "workflow_dispatch") $ refuse "the token is not from a dispatched run"
  runner <- stringField payload "runner_environment"
  when (runner /= "github-hosted") $ refuse "the token is not from a GitHub-hosted runner"
  runId <- stringField payload "run_id"
  when (runId /= T.pack (show (expectedRun x))) $ refuse "the token is for another run than the plan"
  attempt <- stringField payload "run_attempt"
  when (attempt /= T.pack (show (expectedAttempt x))) $
    refuse "the token is for another attempt of the run than the plan"
  sha <- stringField payload "sha"
  subject <- stringField payload "sub"
  pure
    Claims
      { claimsAudience = aud
      , claimsSubject = subject
      , claimsSha = sha
      , claimsRunId = runId
      , claimsRunAttempt = attempt
      }

-- | Whether a payload has a member of a name.
hasMember :: Value -> Text -> Bool
hasMember payload name = case payload of
  Object fields -> KeyMap.member (Key.fromText name) fields
  _ -> False

secondsIn :: Double -> UTCTime
secondsIn seconds = addUTCTime (realToFrac seconds) (UTCTime (toEnum 0) 0)
