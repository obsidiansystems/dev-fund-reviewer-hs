-- | When the comment says that the AI review did not run, though a model
-- was called.
module Dfreview.Job.AssessSpec (spec) where

import Data.Text (Text)
import Dfreview.Job.Assess (didNotRun)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..))
import Test.Hspec

-- | A pass that got twelve answers from the model, and why it stopped.
passNamed :: Text -> Maybe Text -> PassCost
passNamed name stopped = PassCost{passCostName = name, passCostUsd = 0.5, passCostTurns = 12, passCostStopped = stopped}

spec :: Spec
spec = describe "didNotRun" $ do
  let refused = "the model's API answered 401"
      unanswered name why = (passNamed name (Just why)){passCostUsd = 0, passCostTurns = 0}

  it "gives the evidence pass's reason when no pass got an answer from the model" $
    didNotRun (Spend [unanswered "evidence" refused, unanswered "investigate" "time limit"]) `shouldBe` Just refused

  it "gives none when one pass got an answer, before or after one that did not" $ do
    didNotRun (Spend [passNamed "evidence" Nothing, unanswered "investigate" refused]) `shouldBe` Nothing
    didNotRun (Spend [unanswered "evidence" refused, passNamed "investigate" (Just "cost limit")]) `shouldBe` Nothing

  it "gives none when there was no pass" $
    didNotRun (Spend []) `shouldBe` Nothing
