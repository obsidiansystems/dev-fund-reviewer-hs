-- | LocalNet's tokens, the reading of what provisioning printed, and the
-- file a run on LocalNet reads.
module Dfreview.Sandbox.Localnet.ProvisionSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Localnet.Provision
import Test.Hspec

-- | What provision.sh prints when every step works.
printed :: Text
printed =
  T.unlines
    ( ["step ready 12.30 s at 10:00:00.000", "try 1 onboarding alice failed at 10:00:05.000"]
        <> ["party " <> name <> " " <> name <> "::1220abcd" | name <- testParties]
        <> ["synchronizer global-domain::1220ffff", "balance alice 200000.0000000000", "done 61.02 s"]
    )

spec :: Spec
spec = describe "Dfreview.Sandbox.Localnet.Provision" $ do
  describe "jwt" $ do
    -- the token Python's hmac and base64 modules give for this header,
    -- payload and secret
    it "signs a user's token with LocalNet's public secret" $
      jwt "alice"
        `shouldBe` "eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.eyJzdWIiOiJhbGljZSIsImF1ZCI6Imh0dHBzOi8vY2FudG9uLm5ldHdvcmsuZ2xvYmFsIn0.IW37iFxNZnneVIU6xzPimrW8wVwMNi6BZoVe2hbvPxI"

    it "gives each user a different token of three parts" $ do
      length (T.splitOn "." (jwt "alice")) `shouldBe` 3
      jwt "alice" `shouldNotBe` jwt "bob"

  describe "parseProvision" $ do
    it "reads every party and the synchronizer" $
      case parseProvision printed of
        Left why -> expectationFailure (T.unpack why)
        Right provisioned -> do
          Map.lookup "alice" (provisionedParties provisioned) `shouldBe` Just "alice::1220abcd"
          Map.size (provisionedParties provisioned) `shouldBe` length testParties
          provisionedSynchronizer provisioned `shouldBe` "global-domain::1220ffff"

    it "says which step failed" $
      parseProvision (printed <> "failed tap alice\n") `shouldBe` Left "provisioning failed: tap alice"

    it "does not take an output that stops before its last line" $
      parseProvision (T.replace "done 61.02 s\n" "" printed) `shouldBe` Left "provisioning did not finish"

    it "names a party that was not reported" $
      parseProvision (T.replace "party carol carol::1220abcd\n" "" printed)
        `shouldBe` Left "provisioning reported no party id for carol"

    it "does not take a party id that a shell would read as more than a word" $
      parseProvision (T.replace "bob::1220abcd" "bob;$(id)" printed)
        `shouldBe` Left "provisioning reported no party id for bob"

  describe "localnetEnv" $
    it "writes plain NAME=value lines with the parties, users, tokens, loopback endpoints and the name of the uploaded package" $
      case parseProvision printed of
        Left why -> expectationFailure (T.unpack why)
        Right provisioned -> do
          let rows = T.lines (localnetEnv "0.9.4" provisioned)
          rows `shouldSatisfy` elem "LOCALNET_VERSION=0.9.4"
          rows `shouldSatisfy` elem "LOCALNET_ALICE_PARTY=alice::1220abcd"
          rows `shouldSatisfy` elem "CANTON_APP_PROVIDER_PARTY=app_provider::1220abcd"
          rows `shouldSatisfy` elem "LOCALNET_APP_PROVIDER_JSON_API_URL=http://localhost:3975"
          rows `shouldSatisfy` elem "LOCALNET_TOKEN_URL=http://localhost:3980/token"
          rows `shouldSatisfy` elem ("LOCALNET_ALICE_TOKEN=" <> jwt "alice")
          rows `shouldSatisfy` elem "LOCALNET_ALICE_USER=alice"
          rows `shouldSatisfy` elem "LOCALNET_LICENSING_PACKAGE=#quickstart-licensing"
          -- nothing a shell would read as more than an assignment
          filter (not . T.isPrefixOf "#") rows `shouldSatisfy` all (T.all (`notElem` (" $`;&|<>()'\"" :: String)))

  describe "bareAddresses" $
    it "names the addresses of the Ledger API that have no http://" $
      bareAddresses `shouldBe` ["CANTON_GRPC_LEDGER_API_URL", "CANTON_APP_USER_GRPC_LEDGER_API_URL"]
