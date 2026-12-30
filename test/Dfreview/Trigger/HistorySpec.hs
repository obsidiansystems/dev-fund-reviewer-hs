-- | The bot's daily limit on reviews of all issues: which runs of GitHub's
-- list count as dispatched before a run, which of them an issue's state is
-- rebuilt from, and what the start says at the limit.
module Dfreview.Trigger.HistorySpec (spec) where

import Data.Aeson (eitherDecode, object, (.=))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Dfreview.StandIn (answeringPages, pagesFrom)
import Dfreview.Trigger.History
import Dfreview.Types.Run (Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Test.Hspec

spec :: Spec
spec = do
  describe "dispatchedBefore" $ do
    it "counts the runs of this UTC day that were dispatched before the run that asks" $
      map workflowRunId (dispatchedBefore noon 30 [run 10 "2026-11-20T08:00:00Z", run 20 "2026-11-20T09:00:00Z", run 30 "2026-11-20T11:59:00Z"]) `shouldBe` [10, 20]

    it "does not count the run that asks, nor a run dispatched after it" $
      dispatchedBefore noon 20 [run 20 "2026-11-20T09:00:00Z", run 30 "2026-11-20T09:00:01Z"] `shouldBe` []

    it "does not count yesterday's runs" $
      dispatchedBefore noon 30 [run 10 "2026-11-19T23:59:59Z", run 30 "2026-11-20T11:59:00Z"] `shouldBe` []

    it "counts of two runs of the same second only the one with the smaller id" $ do
      let both = [run 20 "2026-11-20T09:00:00Z", run 21 "2026-11-20T09:00:00Z"]
      dispatchedBefore noon 20 both `shouldBe` []
      map workflowRunId (dispatchedBefore noon 21 both) `shouldBe` [20]

    it "counts every run of the day when the list does not hold the run that asks" $
      map workflowRunId (dispatchedBefore noon 99 [run 10 "2026-11-20T08:00:00Z", run 20 "2026-11-20T09:00:00Z"]) `shouldBe` [10, 20]

  describe "rebuiltState" $ do
    it "holds a run of the issue as a charged one, and nothing else" $
      rebuiltState 7 [run 10 "2026-11-20T08:00:00Z"]
        `shouldBe` (emptyState 7){stateRuns = [RunEntry 10 (at "2026-11-20T08:00:00Z") Nothing ByReport True False]}

    it "charges a run whatever started it, unless the daily pass did" $ do
      let runs = [named ("dfreview #7 · " <> trigger) | trigger <- ["report", "report-edit", "command", "label", "daily", "manual"]]
      [(entryVia entry, entryCharged entry) | entry <- stateRuns (rebuiltState 7 runs)]
        `shouldBe` [(ByReport, True), (ByReportEdit, True), (ByCommand, True), (ByLabel, True), (ByDaily, False), (ByManual, True)]

    it "holds no run of another issue" $
      rebuiltState 7 (map named ["dfreview #70 · report", "dfreview #17 · report", "dfreview #8 · report"]) `shouldBe` emptyState 7

    it "holds no run whose name the workflow does not give" $
      rebuiltState 7 (map named ["Dev Fund Reviewer (review)", "dfreview #7", "dfreview #07 · report", "dfreview #7 · nightly"]) `shouldBe` emptyState 7

    it "with dispatchedBefore, holds today's runs before the run that asks, also one of the same second" $ do
      let listed = [run 31 "2026-11-20T09:00:00Z", run 30 "2026-11-20T09:00:00Z", run 20 "2026-11-20T09:00:00Z", run 10 "2026-11-19T23:59:59Z"]
      map entryRun (stateRuns (rebuiltState 7 (dispatchedBefore noon 30 listed))) `shouldBe` [20]

  describe "capRefusal" $ do
    it "lets a review start below the limit" $
      capRefusal ByReport 30 (Right 29) `shouldBe` Nothing

    it "stops a review at the limit, and says that the daily pass comes back to a new or changed report" $
      [capRefusal trigger 30 (Right 30) | trigger <- [ByReport, ByReportEdit, ByDaily]]
        `shouldBe` replicate 3 (Just "Not run: the bot's limit of 30 reviews a day on all milestones (UTC) is reached. The next daily pass looks at this issue again.")

    it "takes the limit as reached when the runs could not be counted" $
      capRefusal ByReport 30 (Left "GitHub answered 403")
        `shouldBe` Just "Not run: today's reviews could not be counted (GitHub answered 403), so the bot's limit of 30 reviews a day could not be checked. The next daily pass looks at this issue again."

    it "tells a person who asked for the review when to ask again, since the daily pass starts none of an unchanged report" $ do
      [capRefusal trigger 30 (Right 30) | trigger <- [ByCommand, ByLabel, ByManual]]
        `shouldBe` replicate 3 (Just "Not run: the bot's limit of 30 reviews a day on all milestones (UTC) is reached. Ask again after 00:00 UTC.")
      capRefusal ByCommand 30 (Left "GitHub answered 403")
        `shouldBe` Just "Not run: today's reviews could not be counted (GitHub answered 403), so the bot's limit of 30 reviews a day could not be checked. Ask again later."

  describe "WorkflowRun" $ do
    it "reads a run as GitHub's Actions API lists it" $
      eitherDecode "{\"id\": 30433642, \"name\": \"Review #554\", \"display_title\": \"dfreview #554 \\u00b7 manual\", \"event\": \"workflow_dispatch\", \"status\": \"queued\", \"conclusion\": null, \"run_attempt\": 1, \"created_at\": \"2026-11-20T09:00:00Z\", \"updated_at\": \"2026-11-20T09:00:05Z\"}"
        `shouldBe` Right (run 30433642 "2026-11-20T09:00:00Z"){workflowRunTitle = "dfreview #554 · manual"}

  describe "readRunsOfDay" $
    it "reads the day's runs from every page of GitHub's list, and gives no count of a list that fills ten pages" $ do
      let firstPage = "/repos/canton-foundation/canton-dev-fund/actions/workflows/dfreview-review.yml/runs?event=workflow_dispatch&exclude_pull_requests=true&created=%3E%3D2026-11-20&per_page=100"
          listed count = object ["workflow_runs" .= replicate count (object ["id" .= (10 :: Int), "created_at" .= noon, "display_title" .= ("dfreview #7 · report" :: Text)])]
          -- the number of runs that were read of a list with this many on each page
          counted pages = do
            (gh, _) <- answeringPages (pagesFrom firstPage (map listed pages))
            fmap length <$> readRunsOfDay gh noon
      counted [100, 100, 1] `shouldReturn` Right 201
      counted (replicate 9 100 <> [99]) `shouldReturn` Right 999
      counted (replicate 10 100) `shouldReturn` Left "the list has 1000 runs or more"

noon :: UTCTime
noon = at "2026-11-20T12:00:00Z"

-- | A run on issue 7 that a report started.
run :: Int -> String -> WorkflowRun
run ident created = WorkflowRun{workflowRunId = ident, workflowRunCreatedAt = at created, workflowRunTitle = "dfreview #7 · report"}

-- | A run of the morning with this name.
named :: Text -> WorkflowRun
named title = (run 10 "2026-11-20T08:00:00Z"){workflowRunTitle = title}

at :: String -> UTCTime
at text = fromMaybe (error ("not a time: " <> text)) (iso8601ParseM text)
