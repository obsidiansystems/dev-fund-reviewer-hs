-- | The limits of a review, as @config/limits.json@ gives them.
module Dfreview.Config.LimitsSpec (spec) where

import Data.Aeson (Object, Result (..), Value (..), fromJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (isInfixOf)
import Data.Time (Day (..), UTCTime (..))
import Dfreview.Config (Root (..), loadJson)
import Dfreview.Config.Limits (Limits (..), TestLimits (..), hostDeadline, loadLimits, minutesAfter, testsEndBy)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Config.Limits" $ do
  describe "TestLimits" $
    it "takes the minutes kept for the verdicts from the file, and refuses a file that does not name them" $ do
      fmap testMinutesForVerdicts <$> testEnvironment (KeyMap.insert "minutesForVerdicts" (Number 45)) `shouldReturn` Success 45
      unnamed <- testEnvironment (KeyMap.delete "minutesForVerdicts")
      unnamed `shouldSatisfy` \case
        Error why -> "minutesForVerdicts" `isInfixOf` why
        Success _ -> False

  describe "testsEndBy" $
    it "is as many minutes before the review's deadline as the limits keep for the verdicts" $ do
      limits <- limitsTestEnvironment <$> loadLimits (Root ".")
      let at minute = UTCTime (ModifiedJulianDay 66000) (60 * minute)
      [testsEndBy limits{testMinutesForVerdicts = kept} (at 120) | kept <- [30, 45]] `shouldBe` [at 90, at 75]

  describe "hostDeadline" $
    it "is five minutes after the tests end at the latest: minute 95 of 120 when 30 are kept for the verdicts" $ do
      limits <- limitsTestEnvironment <$> loadLimits (Root ".")
      let start = UTCTime (ModifiedJulianDay 66000) 0
      hostDeadline limits{testMinutesForVerdicts = 30} (minutesAfter 120 start) `shouldBe` minutesAfter 95 start

-- | The limits of the test environment, read from the bot's own file after
-- this change to them.
testEnvironment :: (Object -> Object) -> IO (Result TestLimits)
testEnvironment change = do
  file <- loadJson (Root ".") "config/limits.json"
  pure $ case KeyMap.lookup "testEnvironment" file of
    Just (Object environment) -> fromJSON (Object (change environment))
    _ -> Error "config/limits.json has no testEnvironment"
