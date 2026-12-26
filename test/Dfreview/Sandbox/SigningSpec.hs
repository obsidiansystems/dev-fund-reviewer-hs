-- | What a review takes of the test host's signature: a result signed by a
-- listed key for this plan is taken; a tampered, foreign, unsigned or
-- unknown-key one is refused.
module Dfreview.Sandbox.SigningSpec (spec, samplePlan) where

import Crypto.Error (eitherCryptoError)
import Crypto.PubKey.Ed25519 qualified as Ed
import Crypto.Random (getRandomBytes)
import Data.Base64.Types (extractBase64)
import Data.ByteArray qualified as BA
import Data.ByteString (ByteString)
import Data.ByteString.Base64 qualified as Base64
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Dfreview.Config (HostKey (..), Root (..), loadHostKeys)
import Dfreview.Sandbox.Signing (acceptResult, keyIdOf, planDigest, signResult)
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Types.Sandbox (Plan (..), SandboxResult (..), Signed (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Signing" $ do
  it "takes a result its own key signed" $
    withKey $ \secret key -> do
      let signed = signResult (Just secret) sampleResult
      acceptResult [key] False samplePlan signed `shouldBe` Right sampleResult

  it "refuses a result whose payload was changed after signing" $
    withKey $ \secret key -> do
      let signed = signResult (Just secret) sampleResult
          tampered = signed{signedPayload = T.replace "\"run\":1" "\"run\":2" (signedPayload signed)}
      case acceptResult [key] False samplePlan tampered of
        Left reason -> reason `shouldSatisfy` T.isInfixOf "does not verify"
        Right _ -> expectationFailure "a tampered result was taken"

  it "refuses a result made for another plan" $
    withKey $ \secret key -> do
      let other = sampleResult{resultPlanSha256 = T.replicate 64 "0"}
          signed = signResult (Just secret) other
      case acceptResult [key] False samplePlan signed of
        Left reason -> reason `shouldSatisfy` T.isInfixOf "another plan"
        Right _ -> expectationFailure "a result for another plan was taken"

  it "refuses a result signed with a key the config does not list" $
    withKey $ \secret _ ->
      withKey $ \_ otherKey -> do
        let signed = signResult (Just secret) sampleResult
        case acceptResult [otherKey] False samplePlan signed of
          Left reason -> reason `shouldSatisfy` T.isInfixOf "does not list"
          Right _ -> expectationFailure "a result of an unknown key was taken"

  it "refuses an unsigned result unless it is allowed" $
    withKey $ \_ key -> do
      let signed = signResult Nothing sampleResult
      acceptResult [key] False samplePlan signed `shouldSatisfy` isLeft
      acceptResult [key] True samplePlan signed `shouldBe` Right sampleResult

  describe "config/test-host.json" $
    it "lists at least one key, and each under the id made from its bytes" $ do
      keys <- loadHostKeys (Root ".")
      keys `shouldSatisfy` (not . null)
      traverse (fmap keyIdOf . Base64.decodeBase64Untyped . TE.encodeUtf8 . hostKeyPublicKey) keys
        `shouldBe` Right (map hostKeyId keys)

-- | Runs a check with a fresh Ed25519 key pair, secret and matching host
-- key, so nothing is fixed across runs.
withKey :: (Ed.SecretKey -> HostKey -> IO ()) -> IO ()
withKey check = do
  secret <- getRandomBytes 32 :: IO ByteString
  case eitherCryptoError (Ed.secretKey secret) of
    Left problem -> expectationFailure ("a test key could not be made: " <> show problem)
    Right key -> check key (hostKeyOf key)

hostKeyOf :: Ed.SecretKey -> HostKey
hostKeyOf secret =
  let public = BA.convert (Ed.toPublic secret) :: ByteString
   in HostKey{hostKeyId = keyIdOf public, hostKeyPublicKey = base64Of public}

base64Of :: ByteString -> Text
base64Of = extractBase64 . Base64.encodeBase64

isLeft :: Either a b -> Bool
isLeft = either (const True) (const False)

samplePlan :: Plan
samplePlan =
  Plan
    { planIssue = 7
    , planRun = 1
    , planAttempt = 1
    , planDeadline = UTCTime (fromGregorian 2026 1 1) (secondsToDiffTime 0)
    , planTargets = [Target "owner/name" "abc123" "the report names it" False True []]
    , planPackages = []
    , planQueued = []
    }

sampleResult :: SandboxResult
sampleResult =
  SandboxResult
    { resultPlanSha256 = planDigest samplePlan
    , resultIssue = 7
    , resultRun = 1
    , resultRuns = []
    , resultNotes = []
    }
