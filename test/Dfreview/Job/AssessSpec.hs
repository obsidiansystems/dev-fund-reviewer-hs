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
  it "names the first pass's stop, which only the spend before the assess job keeps" $
    stoppedEarly (Spend [passNamed "evidence" (Just "token limit"), passNamed "investigate" (Just "time limit")]) [Nothing, Nothing]
      `shouldBe` Just "time limit"

  it "names the first pass's stop before a later pass's" $
    stoppedEarly (Spend [passNamed "investigate" (Just "cost limit")]) [Just "time limit", Nothing]
      `shouldBe` Just "cost limit"

  it "names a later pass's stop, the earliest one, when the first pass ended by itself" $ do
    stoppedEarly (Spend [passNamed "investigate" Nothing]) [Just "time limit", Just "cost limit"]
      `shouldBe` Just "time limit"
    stoppedEarly (Spend [passNamed "investigate" Nothing]) [Nothing, Just "cost limit"]
      `shouldBe` Just "cost limit"

  it "names no stop when only the evidence pass stopped, which judges no criterion" $
    stoppedEarly (Spend [passNamed "evidence" (Just "token limit"), passNamed "investigate" Nothing]) [Nothing, Nothing]
      `shouldBe` Nothing
