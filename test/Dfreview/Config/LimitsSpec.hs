-- | The limits of a review, as @config/limits.json@ gives them.
module Dfreview.Config.LimitsSpec (spec) where

import Data.Aeson (Object, Result (..), Value (..), fromJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (isInfixOf)
import Dfreview.Config (Root (..), loadJson)
import Dfreview.Config.Limits (TestLimits (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Config.Limits" $
  describe "TestLimits" $
    it "takes the minutes kept for the verdicts from the file, and refuses a file that does not name them" $ do
      fmap testMinutesForVerdicts <$> testEnvironment (KeyMap.insert "minutesForVerdicts" (Number 45)) `shouldReturn` Success 45
      unnamed <- testEnvironment (KeyMap.delete "minutesForVerdicts")
      unnamed `shouldSatisfy` \case
        Error why -> "minutesForVerdicts" `isInfixOf` why
        Success _ -> False

-- | The limits of the test environment, read from the bot's own file after
-- this change to them.
testEnvironment :: (Object -> Object) -> IO (Result TestLimits)
testEnvironment change = do
  file <- loadJson (Root ".") "config/limits.json"
  pure $ case KeyMap.lookup "testEnvironment" file of
    Just (Object environment) -> fromJSON (Object (change environment))
    _ -> Error "config/limits.json has no testEnvironment"
