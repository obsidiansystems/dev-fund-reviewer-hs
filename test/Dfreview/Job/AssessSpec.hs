-- | Which stop of a model pass the comment names when the AI review
-- stopped early.
module Dfreview.Job.AssessSpec (spec) where

import Data.Text (Text)
import Dfreview.Job.Assess (stoppedEarly)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..))
import Test.Hspec

passNamed :: Text -> Maybe Text -> PassCost
passNamed name stopped = PassCost{passCostName = name, passCostUsd = 0.5, passCostTurns = 12, passCostStopped = stopped}

spec :: Spec
spec = describe "stoppedEarly" $ do
  it "names the first pass's stop before a later pass's" $
    stoppedEarly (Spend [passNamed "investigate" (Just "cost limit"), passNamed "runs" (Just "time limit")])
      `shouldBe` Just "cost limit"

  it "names a later pass's stop, the earliest one, when the first pass ended by itself or did not run" $ do
    stoppedEarly (Spend [passNamed "investigate" Nothing, passNamed "runs" (Just "time limit"), passNamed "refute" (Just "cost limit")])
      `shouldBe` Just "time limit"
    stoppedEarly (Spend [passNamed "refute" (Just "cost limit")])
      `shouldBe` Just "cost limit"

  it "passes over the stop of the evidence pass, which judges no criterion" $ do
    stoppedEarly (Spend [passNamed "evidence" (Just "token limit"), passNamed "investigate" (Just "time limit")])
      `shouldBe` Just "time limit"
    stoppedEarly (Spend [passNamed "evidence" (Just "token limit"), passNamed "investigate" Nothing])
      `shouldBe` Nothing
