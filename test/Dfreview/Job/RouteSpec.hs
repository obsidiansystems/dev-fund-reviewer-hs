-- | What the routing job leaves for the workflow's other jobs.
module Dfreview.Job.RouteSpec (spec) where

import Control.Exception (AsyncException (UserInterrupt), toException)
import Data.Aeson (Value (Null), object, (.=))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Dfreview.Artifact (outputLine)
import Dfreview.Job.Route (dailyRuns, outputJson, readFailure)
import Dfreview.Trigger (Who (..))
import Dfreview.Types.People (Capacity (..))
import Dfreview.Types.State (emptyState)
import Test.Hspec

spec :: Spec
spec = do
  describe "outputJson" $ do
    it "writes a review to dispatch on one line, which a job output must be" $
      outputLine "runs" (outputJson [run]) `shouldBe` Right ("runs=" <> outputJson [run] <> "\n")
    it "writes an empty list too, so the workflow's condition sees it" $
      outputJson [] `shouldBe` "[]"

  describe "dailyRuns" $ do
    it "skips an issue that could not be read, with an error on one line that names it, and starts the others" $
      dailyRuns [Right (changed 7), Left (8, "user error (GitHub answered 502: Bad Gateway)\r\n::warning::a second line"), Right (changed 9)]
        `shouldBe` ([daily 7, daily 9], ["::error::Daily pass: issue 8 is skipped, as it could not be read: user error (GitHub answered 502: Bad Gateway)"])

    it "starts no review of an issue without a report, and at most 50 in all" $ do
      dailyRuns [Right (changed 7){whoReported = False}, Right (changed 9)] `shouldBe` ([daily 9], [])
      dailyRuns (map (Right . changed) [1 .. 51]) `shouldBe` (map daily [1 .. 50], [])

  describe "readFailure" $
    it "lets an interrupt stop the pass, and takes any other exception for a failed read" $
      map (isJust . readFailure) [toException UserInterrupt, toException (userError "GitHub answered 502")]
        `shouldBe` [False, True]

run :: Value
run =
  object
    [ "issue" .= (554 :: Int)
    , "trigger" .= ("report" :: Text)
    , "actor" .= ("a-grantee" :: Text)
    , "comment_id" .= (5052988455 :: Int)
    , "mode" .= ("review" :: Text)
    ]

-- | The run the daily pass dispatches for an issue.
daily :: Int -> Value
daily n =
  object
    [ "issue" .= n
    , "trigger" .= ("daily" :: Text)
    , "actor" .= ("" :: Text)
    , "comment_id" .= Null
    , "mode" .= ("review" :: Text)
    ]

-- | An open milestone issue with a report that no posted review has read.
changed :: Int -> Who
changed n =
  Who
    { whoIssue = n
    , whoMilestone = True
    , whoExcluded = False
    , whoOpen = True
    , whoCapacity = const AsOther
    , whoTeamStaff = const False
    , whoReported = True
    , whoPostedReport = const False
    , whoCouldBeReport = const True
    , whoBodyCouldBeReport = const True
    , whoReportHash = "hash-of-now"
    , whoState = emptyState n
    , whoNow = UTCTime (fromGregorian 2026 10 28) 0
    , whoRunsPerDay = 3
    , whoBotLogin = "dev-fund-reviewer[bot]"
    , whoStartLabel = ""
    }
