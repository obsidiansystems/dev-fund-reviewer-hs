module Dfreview.Eval.FrameSpec (spec) where

import Data.Aeson (FromJSON, ToJSON, eitherDecode, encode)
import Data.ByteString.Char8 qualified as BC
import Data.Either (isLeft)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Eval.Frame
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Frame" $ do
  describe "parseInstant" $ do
    it "reads an ISO time with Z" $
      parseInstant "2026-06-30T13:03:42Z" `shouldBe` Just (read "2026-06-30 13:03:42 UTC" :: UTCTime)

    it "reads an ISO time with an offset" $
      parseInstant "2026-06-30T13:03:42-04:00" `shouldBe` Just (read "2026-06-30 17:03:42 UTC" :: UTCTime)

    it "reads fractional seconds" $
      parseInstant "2026-06-30T13:03:42.5Z" `shouldBe` Just (read "2026-06-30 13:03:42.5 UTC" :: UTCTime)

    it "refuses a time without an offset" $ do
      parseInstant "2026-06-30T13:03:42" `shouldBe` (Nothing :: Maybe UTCTime)
      parseInstant "not a time" `shouldBe` (Nothing :: Maybe UTCTime)
      parseInstant "2026-06-30" `shouldBe` (Nothing :: Maybe UTCTime)

    it "reads back what formatInstant writes" $ do
      let t = read "2026-06-30 13:03:42 UTC" :: UTCTime
      parseInstant (formatInstant t) `shouldBe` Just t

  describe "the names of the enumerations" $ do
    it "round-trips every kind" $ roundTrips [minBound .. maxBound :: Kind]
    it "round-trips every label" $ roundTrips [minBound .. maxBound :: FrameLabel]
    it "round-trips every confidence" $ roundTrips [minBound .. maxBound :: Confidence]
    it "round-trips every stratum" $ roundTrips [minBound .. maxBound :: Stratum]

    it "writes the names labels.json uses" $ do
      encode Da187Monthly `shouldBe` "\"da-187-monthly\""
      encode LabelSentBack `shouldBe` "\"sent-back\""
      encode High `shouldBe` "\"high\""

    it "refuses an unknown name" $
      (eitherDecode "\"weekly\"" :: Either String Kind) `shouldSatisfy` isLeft

  describe "Confidence" $
    it "orders the surer label higher" $
      High > Medium `shouldBe` True

  describe "labelStratum" $
    it "puts accepted and sent-back labels in their strata, and no other" $ do
      labelStratum LabelAccepted `shouldBe` Just Accepted
      labelStratum LabelSentBack `shouldBe` Just SentBack
      labelStratum LabelClosedNotAccepted `shouldBe` Nothing

  describe "decodeFrame" $ do
    it "returns the issues in number order" $
      fmap (map frameIssueNumber . frameIssues) (decodeFrame "f" (frameWith [30, 10, 20])) `shouldBe` Right [10, 20, 30]

    it "refuses a number listed twice, naming it once" $
      decodeFrame "f" (frameWith [10, 20, 10, 10]) `shouldBe` Left "f: 10: listed 3 times"

    it "refuses a number that is not positive" $
      decodeFrame "f" (frameWith [0, 5]) `shouldBe` Left "f: 0: not a positive issue number"

    it "finds an issue by its number" $ do
      let found = either (const Nothing) (\f -> frameIssue f 20) (decodeFrame "f" (frameWith [10, 20]))
      fmap frameIssueNumber found `shouldBe` Just 20

  describe "readFrame" $
    it "reads eval/labels.json" $ do
      frame <- readFrame "eval/labels.json"
      fmap (length . frameIssues) frame `shouldBe` Right 125

roundTrips :: (Eq a, Show a, ToJSON a, FromJSON a) => [a] -> Expectation
roundTrips = mapM_ (\x -> eitherDecode (encode x) `shouldBe` Right x)

-- | A frame file with one project issue per number, in the given order.
frameWith :: [Int] -> BC.ByteString
frameWith ns =
  BC.pack . T.unpack $
    "{\"version\":1,\"snapshot\":\"2026-10-28\",\"issues\":["
      <> T.intercalate "," [T.pack ("{\"number\":" <> show n <> ",\"kind\":\"project\"}") | n <- ns]
      <> "]}"
