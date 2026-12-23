-- | When the comment says that the AI review did not run, though a model
-- was called, and which stop of a model pass it names when the review
-- stopped early.
module Dfreview.Job.AssessSpec (spec) where

import Data.Text (Text)
import Dfreview.Job.Assess (didNotRun, stoppedEarly)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..))
import Test.Hspec

-- | A pass that got twelve answers from the model, and why it stopped.
passNamed :: Text -> Maybe Text -> PassCost
passNamed name stopped = PassCost{passCostName = name, passCostUsd = 0.5, passCostTurns = 12, passCostStopped = stopped}

spec :: Spec
spec = do
  describe "didNotRun" $ do
    let refused = "the model's API answered 401"
        unanswered name why = (passNamed name (Just why)){passCostUsd = 0, passCostTurns = 0}

    it "gives the evidence pass's reason when no pass got an answer from the model" $
      didNotRun (Spend [unanswered "evidence" refused, unanswered "investigate" "time limit"]) `shouldBe` Just refused

    it "gives none when one pass got an answer, before or after one that did not" $ do
      didNotRun (Spend [passNamed "evidence" (Just "cost limit"), unanswered "investigate" refused]) `shouldBe` Nothing
      didNotRun (Spend [unanswered "evidence" refused, passNamed "investigate" Nothing]) `shouldBe` Nothing

    it "gives none when there was no pass" $
      didNotRun (Spend []) `shouldBe` Nothing

  describe "stoppedEarly" $ do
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
