module Dfreview.Eval.BeaconSpec (spec) where

import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Eval.Beacon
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
        `shouldSatisfy` \r -> case r of
          Left why -> T.isInfixOf "not sha256 of its signature" why
          Right _ -> False

    it "refuses a randomness that is not 64 lower-case hex digits" $ do
      seedFrom (Beacon 1 "087D80F7F182DD44F184AA86CA34488853EBCC04F0C60D5294919A466B463831" "ab" Nothing)
        `shouldSatisfy` \r -> case r of
          Left why -> T.isInfixOf "not 64 lower-case hex" why
          Right _ -> False
      seedFrom (Beacon 1 "087d" "ab" Nothing)
        `shouldSatisfy` \r -> case r of
          Left why -> T.isInfixOf "not 64 lower-case hex" why
          Right _ -> False

    it "refuses a round below 1" $
      seedFrom (Beacon 0 "087d80f7f182dd44f184aa86ca34488853ebcc04f0c60d5294919a466b463831" "ab" Nothing)
        `shouldBe` Left "the beacon names no round"
