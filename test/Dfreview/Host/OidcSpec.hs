-- | 'Dfreview.Host.Oidc.verifyToken' on tokens this test signs itself,
-- without the library the host checks them with: a good one is accepted,
-- and each claim or signature the host relies on, when wrong or missing,
-- refuses it.
module Dfreview.Host.OidcSpec (spec) where

import Control.Lens (set)
import Crypto.Hash (SHA256 (..))
import Crypto.JOSE.JWK (JWKSet (..), fromRSAPublic, jwkKid)
import Crypto.PubKey.RSA (PrivateKey (..), PublicKey)
import Crypto.PubKey.RSA.PKCS15 qualified as PKCS15
import Data.Aeson (Key, Value (..), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Base64.Types (extractBase64)
import Data.ByteString (ByteString)
import Data.ByteString.Base64.URL qualified as Base64
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Config (fundRepo)
import Dfreview.Host.Oidc
import Dfreview.Host.TestKeys (otherTestKey, testKey)
import Test.Hspec

-- The clock the tokens name ------------------------------------------------

-- | The time of the tests, in the seconds since 1970 that a token's times
-- are written in. The tokens below expire 600 seconds after it, or 1,000
-- seconds before it.
now :: UTCTime
now = posixSecondsToUTCTime 1_800_000_000

-- The plan the token is for ------------------------------------------------

bodySha256 :: Text
bodySha256 = T.replicate 64 "a"

audience :: Text
audience = "https://host.example"

expected :: Expected
expected =
  Expected
    { expectedIssuer = "https://token.actions.githubusercontent.com"
    , expectedAudience = audience
    , expectedPlanSha256 = bodySha256
    , expectedRepository = fundRepo
    , expectedRepositoryId = "1156484704"
    , expectedOwnerId = "189780072"
    , expectedRun = 7
    , expectedAttempt = 2
    }

-- Tokens, made and signed here ---------------------------------------------

base64Url :: ByteString -> Text
base64Url = extractBase64 . Base64.encodeBase64Unpadded

header :: Value
header = object ["alg" .= ("RS256" :: Text), "kid" .= ("test-key" :: Text)]

claims :: Text -> Int -> Int -> Int -> Text -> Value
claims aud expiry runId attempt repositoryId =
  object
    [ "iss" .= ("https://token.actions.githubusercontent.com" :: Text)
    , "aud" .= aud
    , "exp" .= expiry
    , "repository" .= fundRepo
    , "repository_id" .= repositoryId
    , "repository_owner_id" .= ("189780072" :: Text)
    , "ref" .= ("refs/heads/main" :: Text)
    , "workflow_ref" .= (fundRepo <> "/.github/workflows/dfreview-review.yml@refs/heads/main")
    , "environment" .= ("dfreview-sandbox" :: Text)
    , "event_name" .= ("workflow_dispatch" :: Text)
    , "runner_environment" .= ("github-hosted" :: Text)
    , "run_id" .= T.pack (show runId)
    , "run_attempt" .= T.pack (show attempt)
    , "sha" .= ("0123456789abcdef0123456789abcdef01234567" :: Text)
    , "sub" .= ("repo:canton-foundation/canton-dev-fund:environment:dfreview-sandbox" :: Text)
    ]

goodClaims :: Value
goodClaims = claims (planAudience audience bodySha256) 1_800_000_600 7 2 "1156484704"

-- | A token with a real RS256 signature over its header and payload.
mint :: PrivateKey -> Value -> Value -> IO Text
mint private headerValue payload = do
  let signingInput = base64Url (BL.toStrict (encode headerValue)) <> "." <> base64Url (BL.toStrict (encode payload))
  signature <- either (fail . show) pure (PKCS15.sign Nothing (Just SHA256) private (TE.encodeUtf8 signingInput))
  pure (signingInput <> "." <> base64Url signature)

-- | A set of claims without one of them.
without :: Key -> Value -> Value
without name = \case
  Object members -> Object (KeyMap.delete name members)
  other -> other

-- | A set of claims with one of them set to another text.
withClaim :: Key -> Text -> Value -> Value
withClaim name text = \case
  Object members -> Object (KeyMap.insert name (String text) members)
  other -> other

keySet :: PublicKey -> JWKSet
keySet public = JWKSet [set jwkKid (Just "test-key") (fromRSAPublic public)]

-- The tests -----------------------------------------------------------------

spec :: Spec
spec = do
  let private = testKey
      otherPrivate = otherTestKey
      keys = keySet (private_pub private)
      refused token = verifyToken expected keys now token `shouldSatisfy` isLeft

  describe "verifyToken" $ do
    it "accepts a token of this plan" $ do
      token <- mint private header goodClaims
      case verifyToken expected keys now token of
        Left problem -> expectationFailure (T.unpack problem)
        Right accepted -> do
          claimsRunId accepted `shouldBe` "7"
          claimsRunAttempt accepted `shouldBe` "2"

    it "refuses another plan's digest in the audience" $ do
      token <- mint private header (claims (planAudience audience (T.replicate 64 "b")) 1_800_000_600 7 2 "1156484704")
      refused token

    it "refuses an expired token" $ do
      token <- mint private header (claims (planAudience audience bodySha256) 1_799_999_000 7 2 "1156484704")
      refused token

    it "refuses another repository id" $ do
      token <- mint private header (claims (planAudience audience bodySha256) 1_800_000_600 7 2 "1")
      refused token

    it "refuses another run" $ do
      token <- mint private header (claims (planAudience audience bodySha256) 1_800_000_600 8 2 "1156484704")
      refused token

    it "refuses a token of another workflow of the Fund's repository" $ do
      token <- mint private header (withClaim "workflow_ref" (fundRepo <> "/.github/workflows/other.yml@refs/heads/main") goodClaims)
      refused token

    it "refuses a signature made with another key" $ do
      token <- mint otherPrivate header goodClaims
      verifyToken expected keys now token `shouldSatisfy` isLeft

    it "refuses an unsigned token" $ do
      token <- mint private (object ["alg" .= ("none" :: Text), "kid" .= ("test-key" :: Text)]) goodClaims
      refused token

    it "refuses a token that names another algorithm than RS256" $ do
      token <- mint private (object ["alg" .= ("HS256" :: Text), "kid" .= ("test-key" :: Text)]) goodClaims
      refused token

    it "refuses a token without an expiry, an issuer or an audience" $ do
      mapM_ (\name -> mint private header (without name goodClaims) >>= refused) ["exp", "iss", "aud"]

    it "refuses a token that lacks one of GitHub's claims" $ do
      mapM_
        (\name -> mint private header (without name goodClaims) >>= refused)
        ["sub", "repository", "repository_id", "repository_owner_id", "ref", "workflow_ref", "environment", "event_name", "runner_environment", "run_id", "run_attempt", "sha"]

    it "refuses a token whose audience names this plan and another" $ do
      let both = object ["aud" .= [planAudience audience bodySha256, "https://elsewhere.example" :: Text]]
          merged = case (goodClaims, both) of
            (Object good, Object extra) -> Object (KeyMap.union extra good)
            _ -> goodClaims
      token <- mint private header merged
      refused token

    it "says why a token is refused" $ do
      expired <- mint private header (claims (planAudience audience bodySha256) 1_799_999_000 7 2 "1156484704")
      verifyToken expected keys now expired `shouldBe` Left "the token has expired"
      forged <- mint otherPrivate header goodClaims
      verifyToken expected keys now forged `shouldBe` Left "the token's signature does not verify"
      verifyToken expected keys now "not a token" `shouldSatisfy` isLeft
