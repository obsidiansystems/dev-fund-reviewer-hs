-- | 'Dfreview.Host.Oidc.verifyToken' on tokens this test signs itself: a
-- good one is accepted, and each claim or signature the host relies on,
-- when wrong, refuses it.
module Dfreview.Host.OidcSpec (spec) where

import Crypto.Hash (SHA256 (..))
import Crypto.PubKey.RSA (PrivateKey (..), PublicKey (..))
import Crypto.PubKey.RSA.PKCS15 qualified as PKCS15
import Data.Aeson (Value, encode, object, (.=))
import Data.Base64.Types (extractBase64)
import Data.ByteString (ByteString)
import Data.ByteString.Base64.URL qualified as Base64
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), addUTCTime)
import Dfreview.Config (fundRepo)
import Dfreview.Host.Oidc
import Dfreview.Host.TestKeys (otherTestKey, testKey)
import Test.Hspec

-- The clock the tokens name ------------------------------------------------

epoch :: UTCTime
epoch = UTCTime (toEnum 0) 0

atSeconds :: Int -> UTCTime
atSeconds seconds = addUTCTime (fromIntegral seconds) epoch

now :: UTCTime
now = atSeconds 1_800_000_000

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

jwkOf :: PublicKey -> Jwk
jwkOf public = Jwk "test-key" (public_n public) (public_e public)

-- The tests -----------------------------------------------------------------

spec :: Spec
spec = do
  let private = testKey
      otherPrivate = otherTestKey
      keys = [jwkOf (private_pub private)]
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

    it "refuses a signature made with another key" $ do
      token <- mint otherPrivate header goodClaims
      verifyToken expected keys now token `shouldSatisfy` isLeft

    it "refuses an unsigned token" $ do
      token <- mint private (object ["alg" .= ("none" :: Text), "kid" .= ("test-key" :: Text)]) goodClaims
      refused token
