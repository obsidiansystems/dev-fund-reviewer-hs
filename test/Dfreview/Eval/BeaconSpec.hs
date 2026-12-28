module Dfreview.Eval.BeaconSpec (spec) where

import Data.Aeson (Value, encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Eval.Beacon
import Dfreview.Http (Response (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Beacon" $ do
  describe "roundAt" $ do
    it "gives round 1 at the genesis" $
      roundAt quicknet (read "2023-08-23 15:09:27 UTC" :: UTCTime) `shouldBe` 1

    it "gives the round a time falls in" $
      roundAt quicknet (read "2023-08-23 15:09:30 UTC" :: UTCTime) `shouldBe` 2

    it "rounds up: 1 second into a period is the next round" $
      roundAt quicknet (read "2023-08-23 15:09:31 UTC" :: UTCTime) `shouldBe` 3

  describe "roundOneDayAfter" $ do
    it "adds 24 hours and takes that round" $
      roundOneDayAfter quicknet (read "2023-08-23 15:09:27 UTC" :: UTCTime)
        `shouldBe` roundAt quicknet (read "2023-08-24 15:09:27 UTC" :: UTCTime)

  describe "seedFrom" $ do
    it "accepts a record whose randomness is sha256 of its signature" $
      seedFrom (Beacon 1 "087d80f7f182dd44f184aa86ca34488853ebcc04f0c60d5294919a466b463831" "ab" Nothing)
        `shouldBe` Right "087d80f7f182dd44f184aa86ca34488853ebcc04f0c60d5294919a466b463831"

    it "refuses a record whose randomness is not sha256 of its signature" $
      seedFrom (Beacon 1 "fb8e20fc2e4c3f248c60c39bd652f3c1347298bb977b8b4d5903b85055620603" "ab" Nothing)
        `shouldSatisfy` \case
          Left why -> T.isInfixOf "not sha256 of its signature" why
          Right _ -> False

    it "refuses a randomness that is not 64 lower-case hex digits" $ do
      seedFrom (Beacon 1 "087D80F7F182DD44F184AA86CA34488853EBCC04F0C60D5294919A466B463831" "ab" Nothing)
        `shouldSatisfy` \case
          Left why -> T.isInfixOf "not 64 lower-case hex" why
          Right _ -> False
      seedFrom (Beacon 1 "087d" "ab" Nothing)
        `shouldSatisfy` \case
          Left why -> T.isInfixOf "not 64 lower-case hex" why
          Right _ -> False

    it "reads a signature in either case" $
      seedFrom (Beacon 1 seed "AB" Nothing) `shouldBe` Right seed

    it "refuses a round below 1" $
      seedFrom (Beacon 0 "087d80f7f182dd44f184aa86ca34488853ebcc04f0c60d5294919a466b463831" "ab" Nothing)
        `shouldBe` Left "the beacon names no round"

  describe "relayUrls" $ do
    it "gives the round's address at the League's relay and at Cloudflare's" $
      relayUrls quicknet 7 `shouldBe` Right ("https://api.drand.sh" <> roundPath, "https://drand.cloudflare.com" <> roundPath)

    it "refuses a round below 1" $
      relayUrls quicknet 0 `shouldBe` Left "0 is not a round of the beacon"

  describe "relayAnswer" $ do
    it "takes the round a relay serves" $
      relayAnswer 7 url (answer 200 (served 7 "ab")) `shouldBe` Right (Beacon 7 seed "ab" Nothing)

    it "says why a relay does not serve the round" $
      map
        (relayAnswer 7 url)
        [Left "timed out\nafter 10 seconds", answer 404 (served 7 "ab"), Right (response 200 "not json"), answer 200 (served 8 "ab")]
        `shouldBe` [ Left ("could not read " <> url <> " (timed out)")
                   , Left (url <> " does not serve the round (HTTP 404)")
                   , Left (url <> " answered with no JSON")
                   , Left (url <> " answered with another round than 7")
                   ]

  describe "agreedSeed" $ do
    let agreed = agreedSeed quicknet 7
        good = Right (Beacon 7 seed "ab" Nothing)
    it "gives the seed when both relays serve the round and agree" $
      agreed (good, good) `shouldBe` Right seed

    it "gives the reason of the one relay that does not serve it" $
      map agreed [(Left "first is down", good), (good, Left "second is down")] `shouldBe` [Left "first is down", Left "second is down"]

    it "names both reasons when neither relay serves it" $
      agreed (Left "first is down", Left "second is down")
        `shouldBe` Left "round 7 of quicknet is taken only from two relays that both serve it: first is down; second is down"

    it "refuses the round when the relays disagree" $
      agreed (good, Right (Beacon 7 seed "cd" Nothing))
        `shouldBe` Left "the relays give different values for round 7 of quicknet, so at least one of them is not serving the beacon's"

-- | The randomness that is sha256 of the signature @ab@.
seed :: Text
seed = "087d80f7f182dd44f184aa86ca34488853ebcc04f0c60d5294919a466b463831"

-- | What a relay serves for a round: 'seed' as its randomness, with the
-- given signature.
served :: Integer -> Text -> Value
served n signature = object ["round" .= n, "randomness" .= seed, "signature" .= signature]

-- | The path of round 7 of quicknet at a relay.
roundPath :: Text
roundPath = "/" <> chainHash quicknet <> "/public/7"

url :: Text
url = "https://api.drand.sh" <> roundPath

-- | A relay's answer with this status and JSON.
answer :: Int -> Value -> Either Text Response
answer status = Right . response status . BL.toStrict . encode

response :: Int -> ByteString -> Response
response status body = Response{responseStatus = status, responseBody = body, responseCut = False, responseUrl = url, responseContentType = "application/json"}
