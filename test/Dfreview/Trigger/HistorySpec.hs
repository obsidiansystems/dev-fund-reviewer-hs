-- | The bot's daily limit on reviews of all issues: which runs of GitHub's
-- list count as dispatched before a run, and what the start says at the
-- limit.
module Dfreview.Trigger.HistorySpec (spec) where

import Data.Aeson (eitherDecode)
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Dfreview.Trigger.History
import Test.Hspec

spec :: Spec
spec = do
  describe "dispatchedBefore" $ do
    it "counts the runs of this UTC day that were dispatched before the run that asks" $
      dispatchedBefore noon 30 [run 10 "2026-11-20T08:00:00Z", run 20 "2026-11-20T09:00:00Z", run 30 "2026-11-20T11:59:00Z"] `shouldBe` 2

    it "does not count the run that asks, nor a run dispatched after it" $
      dispatchedBefore noon 20 [run 20 "2026-11-20T09:00:00Z", run 30 "2026-11-20T09:00:01Z"] `shouldBe` 0

    it "does not count yesterday's runs" $
      dispatchedBefore noon 30 [run 10 "2026-11-19T23:59:59Z", run 30 "2026-11-20T11:59:00Z"] `shouldBe` 0

    it "counts of two runs of the same second only the one with the smaller id" $ do
      let both = [run 20 "2026-11-20T09:00:00Z", run 21 "2026-11-20T09:00:00Z"]
      dispatchedBefore noon 20 both `shouldBe` 0
      dispatchedBefore noon 21 both `shouldBe` 1

    it "counts every run of the day when the list does not hold the run that asks" $
      dispatchedBefore noon 99 [run 10 "2026-11-20T08:00:00Z", run 20 "2026-11-20T09:00:00Z"] `shouldBe` 2

  describe "capRefusal" $ do
    it "lets a review start below the limit" $
      capRefusal 30 (Right 29) `shouldBe` Nothing

    it "stops a review at the limit, and says that the daily pass comes back" $
      capRefusal 30 (Right 30)
        `shouldBe` Just "Not run: the bot's limit of 30 reviews a day on all milestones (UTC) is reached. The next daily pass looks at this issue again."

    it "takes the limit as reached when the runs could not be counted" $
      capRefusal 30 (Left "GitHub answered 403")
        `shouldBe` Just "Not run: today's reviews could not be counted (GitHub answered 403), so the bot's limit of 30 reviews a day could not be checked. The next daily pass looks at this issue again."

  describe "WorkflowRun" $ do
    it "reads a run as GitHub's Actions API lists it" $
      eitherDecode "{\"id\": 30433642, \"name\": \"Review #554\", \"event\": \"workflow_dispatch\", \"status\": \"queued\", \"conclusion\": null, \"run_attempt\": 1, \"created_at\": \"2026-11-20T09:00:00Z\", \"updated_at\": \"2026-11-20T09:00:05Z\"}"
        `shouldBe` Right (run 30433642 "2026-11-20T09:00:00Z")

noon :: UTCTime
noon = at "2026-11-20T12:00:00Z"

run :: Int -> String -> WorkflowRun
run ident created = WorkflowRun{workflowRunId = ident, workflowRunCreatedAt = at created}

at :: String -> UTCTime
at text = fromMaybe (error ("not a time: " <> text)) (iso8601ParseM text)
