-- | What the routing job leaves for the workflow's other jobs.
module Dfreview.Job.RouteSpec (spec) where

import Control.Exception (AsyncException (UserInterrupt), toException)
import Data.Aeson (Value (Null), object, (.=))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Dfreview.Artifact (outputLine)
import Dfreview.Job.Route (dailyRuns, outputJson, readFailure, unlinkedOf)
import Dfreview.Trigger (Edit (..), Event (..), Sender (..), Who (..), decide)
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

  describe "unlinkedOf" $ do
    let unreported = (changed 7){whoReported = False}
        posted = CommentCreated 7 100 "Milestone 1 is delivered." (Sender "outsider" False)
        asked who event = unlinkedOf who event (decide who event)

    it "names the issue and the account of a report not linked to the grant, and whether a /verify would link it" $ do
      let readable = unreported{whoPostedReport = (== "outsider")}
      asked readable posted `shouldBe` [unlinked "outsider" True]
      asked unreported posted `shouldBe` [unlinked "outsider" False]

    it "names the author of an issue opened with a report in its body" $
      asked unreported (IssueOpened 7 "Milestone 1 is delivered." (Sender "outsider" False)) `shouldBe` [unlinked "outsider" False]

    it "names the author of an edited text, not its editor" $ do
      asked unreported (CommentEdited 7 100 (editOf "outsider")) `shouldBe` [unlinked "outsider" False]
      asked unreported (IssueEdited 7 (editOf "outsider")) `shouldBe` [unlinked "outsider" False]

    it "asks for no line for a comment that does not read as a report, nor for a label" $ do
      asked unreported{whoCouldBeReport = const False} posted `shouldBe` []
      asked unreported (IssueLabeled 7 "outsider" "other") `shouldBe` []

    it "asks for no line where the grantee set has a report, as another account's text is then a reply" $
      asked (changed 7) posted `shouldBe` []

    it "asks for no line for a text a bot wrote, whoever edited it, nor for a report that starts a run" $ do
      let granteeWho = (changed 7){whoCapacity = const AsGrantee}
          report = IssueOpened 7 "Milestone 1 is delivered." (Sender "acme" False)
      asked unreported (CommentEdited 7 100 (editOf "dev-fund-reviewer[bot]")) `shouldBe` []
      asked granteeWho report `shouldBe` []

run :: Value
run =
  object
    [ "issue" .= (554 :: Int)
    , "trigger" .= ("report" :: Text)
    , "actor" .= ("a-grantee" :: Text)
    , "comment_id" .= (5052988455 :: Int)
    , "mode" .= ("review" :: Text)
    ]

-- | An edit by another account of a report that this account wrote.
editOf :: Text -> Edit
editOf author = Edit{editBody = "Milestone 1 is delivered.", editBy = Sender "editor" False, editAuthor = author, editChanged = True}

-- | The status line the ack job writes for issue 7.
unlinked :: Text -> Bool -> Value
unlinked login linkable = object ["issue" .= (7 :: Int), "login" .= login, "linkable" .= linkable]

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
