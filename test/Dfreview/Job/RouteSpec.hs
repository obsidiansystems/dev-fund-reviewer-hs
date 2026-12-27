-- | What the routing job leaves for the workflow's other jobs.
module Dfreview.Job.RouteSpec (spec) where

import Control.Exception (AsyncException (UserInterrupt), toException)
import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), addUTCTime, getCurrentTime)
import Data.Time.Calendar (fromGregorian)
import Dfreview.Artifact (outputLine)
import Dfreview.Config (Root (..))
import Dfreview.Environment (inActions, withVariables)
import Dfreview.Job.Route (dailyDecisions, decisionLine, outputJson, readFailure, routeJob, runsOf, skippedLine, unlinkedOf)
import Dfreview.StandIn (Answers, Call (..), answering, issueAnswers, milestoneIssue, stateComment, withReviewers)
import Dfreview.Trigger (Code (..), Decision (..), Edit (..), Event (..), Mark (..), Refusal (..), Sender (..), Who (..), decide)
import Dfreview.Trigger.TestWho (baseWho)
import Dfreview.Types.People (Capacity (..))
import Dfreview.Types.State (BotState (..), emptyState)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = do
  describe "outputJson" $ do
    it "writes a review to dispatch on one line, which a job output must be" $
      outputLine "runs" (outputJson [run]) `shouldBe` Right ("runs=" <> outputJson [run] <> "\n")
    it "writes an empty list too, so the workflow's condition sees it" $
      outputJson [] `shouldBe` "[]"

  describe "runsOf" $
    it "starts no review of an issue without a report, and at most 50 in all" $ do
      runsOf (dailyDecisions [(changed 7){whoReported = False}, changed 9]) `shouldBe` [daily 9]
      runsOf (dailyDecisions ((changed 52){whoReported = False} : map changed [1 .. 51])) `shouldBe` map daily [1 .. 50]

  describe "dailyDecisions" $
    it "says why an issue past the 50 starts no review, and keeps an issue's own reason when it has one" $
      map (uncurry decisionLine) (drop 50 (dailyDecisions (map changed [1 .. 51] <> [(changed 52){whoReported = False}])))
        `shouldBe` ["Issue 51: no review starts. The daily pass starts at most 50 reviews.", "Issue 52: no review starts. Daily pass: no delivery report on this issue."]

  describe "skippedLine" $
    it "names an issue that could not be read in an error on one line" $
      skippedLine 8 "user error (GitHub answered 502: Bad Gateway)\r\n::warning::a second line"
        `shouldBe` "::error::Daily pass: issue 8 is skipped, as it could not be read: user error (GitHub answered 502: Bad Gateway)"

  describe "decisionLine" $ do
    it "says that a review starts, or that none does, and why" $ do
      decisionLine 12 (decide (changed 12) Daily) `shouldBe` "Issue 12: a review starts. Daily pass: no posted review has read the delivery report."
      decisionLine 12 (decide (changed 12){whoReported = False} Daily) `shouldBe` "Issue 12: no review starts. Daily pass: no delivery report on this issue."
      decisionLine 12 (Marked (Mark "a1b2c3" "alice-dev" True)) `shouldBe` "Issue 12: no review starts. The comment is a /wrong mark."

    it "gives the first line of a reason alone, since a second one could start a workflow command" $
      decisionLine 12 (No (Refusal CodeIgnored "The event starts nothing.\n::warning::x" Nothing)) `shouldBe` "Issue 12: no review starts. The event starts nothing."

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

  describe "routeJob" $ do
    it "dispatches the review a listed reviewer's /verify asks for, with its comment and its author, and none for someone neither grantee nor listed reviewer" $ do
      let verifying listed = routed "issue_comment" "issue_comment.created.verify.json" (listing listed)
      verifying ["carol-sig"] `shouldReturn` outputs [review 90001 "command" "carol-sig" (Just 7000000005)] []
      verifying [] `shouldReturn` outputs [] []

    it "dispatches the review a delivery report by the grantee set starts, posted or edited, and only a status line for a report by an account not linked to the grant" $ do
      let reporting file linked = routed "issue_comment" file (linking 90001 linked)
      reporting "issue_comment.created.report.json" ["bob-dev"] `shouldReturn` outputs [review 90001 "report" "bob-dev" (Just 7000000003)] []
      reporting "issue_comment.edited.report.json" ["bob-dev"] `shouldReturn` outputs [review 90001 "report-edit" "bob-dev" (Just 7000000003)] []
      reporting "issue_comment.created.report.json" [] `shouldReturn` outputsWith [] [] [unlinkedOn 90001 "bob-dev" False]

    it "dispatches the review a listed reviewer's start label asks for, and none for one added by someone neither grantee nor listed reviewer" $ do
      let labelling listed = routed "issues" "issues.labeled.json" (listing listed)
      labelling ["carol-sig"] `shouldReturn` outputs [review 90001 "label" "carol-sig" Nothing] []
      labelling [] `shouldReturn` outputs [] []

    it "acknowledges a /wrong mark with a +1 on its comment, even one by someone neither grantee nor listed reviewer, and dispatches no review for it" $
      routed "issue_comment" "issue_comment.created.wrong.json" (listing [])
        `shouldReturn` outputs [] [ack 7000000006 "+1"]

    it "asks for a confused reaction to a /verify by the grantee set before its report, and dispatches no review for it" $
      routed "issue_comment" "issue_comment.created.verify.json" (linking 90001 ["carol-sig"])
        `shouldReturn` outputs [] [ack 7000000005 "confused"]

    it "dispatches the review an edit of the grantee's report in the issue's body starts, which names no comment" $
      routed "issues" "issues.edited.body-report.json" (linking 90002 ["alice-dev"])
        `shouldReturn` outputs [review 90002 "report-edit" "alice-dev" Nothing] []

    it "writes empty lists for an event the bot reads nothing from, such as a comment on a pull request, and asks GitHub nothing" $
      routed "issue_comment" "issue_comment.created.pull_request.json" (const (500, Null)) `shouldReturn` outputs [] []

    it "dispatches the daily pass's review of an issue it can read, past one it cannot, and says whether it skipped one" $ do
      now <- getCurrentTime
      let passing open = routed "schedule" "schedule.json" (dailyPass now open)
      passing [8, 7] `shouldReturn` (outputs [daily 7] [] <> "skipped=true\n")
      passing [8] `shouldReturn` (outputs [] [] <> "skipped=true\n")
      passing [7] `shouldReturn` (outputs [daily 7] [] <> "skipped=false\n")

    it "leaves issues that last changed more than 48 hours ago out of the daily pass" $ do
      now <- getCurrentTime
      routed "schedule" "schedule.json" (dailyPass (addUTCTime (-(49 * 3600)) now) [8, 7])
        `shouldReturn` (outputs [] [] <> "skipped=false\n")

-- | The job outputs the route writes for an event of this name, whose
-- payload is in this file of @test\/fixtures\/events@, as GitHub Actions
-- gives them, with dfreview/run as the start label and GitHub answering as
-- the function says.
routed :: String -> FilePath -> Answers -> IO Text
routed name file answer =
  withSystemTempDirectory "dfreview-route" $ \dir -> do
    (gh, _) <- answering answer
    let outputFile = dir </> "output"
        variables =
          [ ("GITHUB_EVENT_NAME", name)
          , ("GITHUB_EVENT_PATH", "test/fixtures/events" </> file)
          , ("GITHUB_OUTPUT", outputFile)
          , ("DFREVIEW_APP_SLUG", "dev-fund-reviewer")
          , ("DFREVIEW_LABEL", "dfreview/run")
          ]
    withVariables variables (inActions (routeJob (Root ".") gh))
    TIO.readFile outputFile

-- | The job outputs that name these runs and these acks.
outputs :: [Value] -> [Value] -> Text
outputs runs acks = outputsWith runs acks []

-- | The same with the status lines on reports by accounts not linked to the
-- grant.
outputsWith :: [Value] -> [Value] -> [Value] -> Text
outputsWith runs acks notices =
  "runs=" <> outputJson runs <> "\nacks=" <> outputJson acks <> "\nunlinked=" <> outputJson notices <> "\n"

-- | The time of the examples that do not read the clock.
at :: UTCTime
at = UTCTime (fromGregorian 2026 10 28) 0

-- | The Fund's repository with a reviewers.yml that lists these logins, and
-- issue 90001 without comments. It is titled Milestone 2 and names no
-- proposal, unlike the issue of the event payloads, so that no proposal is
-- read.
listing :: [Text] -> Answers
listing logins = withReviewers logins (issueAnswers at 90001 "" [])

-- | The Fund's repository with no lists, and this issue, titled Milestone 2,
-- whose bot comment holds a state that links these logins to the grant.
linking :: Int -> [Text] -> Answers
linking number logins = issueAnswers at number "" [stateComment at 1 linked]
  where
    linked = (emptyState number){stateLinked = logins}

-- | The Fund's repository on the daily pass: no lists, and these open
-- milestone issues, which last changed at this time, for a pass that asks
-- for the oldest change first. Issue 8 cannot be read. Issue 7 holds a
-- report by an account a listed reviewer linked to the grant, which changed
-- since the review its bot comment shows.
dailyPass :: UTCTime -> [Int] -> Answers
dailyPass time open call = case T.stripPrefix "/repos/canton-foundation/canton-dev-fund/issues" (callPath call) of
  Just "/8" -> (500, Null)
  Just query
    | "?state=open&sort=updated&direction=asc" `T.isPrefixOf` query -> (200, toJSON (map issue open))
  _ -> issueAnswers time 7 delivered [stateComment time 1 reviewed] call
  where
    issue n = milestoneIssue time n delivered
    delivered = "Delivered: https://github.com/acme/widget/releases/tag/v2.0.0 and https://github.com/acme/widget/pull/12."
    reviewed = (emptyState 7){stateReportHash = Just "hash-of-the-posted-review", stateLinked = ["grantee-one"]}

-- | A review to dispatch, as the job output holds it: the issue, what
-- started it, the login that did, and its comment, if there is one.
review :: Int -> Text -> Text -> Maybe Int -> Value
review issue trigger actor comment =
  object
    [ "issue" .= issue
    , "trigger" .= trigger
    , "actor" .= actor
    , "comment_id" .= comment
    , "mode" .= ("review" :: Text)
    ]

-- | A comment to react to, as the job output holds it: its id, and the
-- reaction.
ack :: Int -> Text -> Value
ack comment content = object ["comment" .= comment, "content" .= content]

run :: Value
run = review 554 "report" "a-grantee" (Just 5052988455)

-- | An edit by another account of a report that this account wrote.
editOf :: Text -> Edit
editOf author = Edit{editBody = "Milestone 1 is delivered.", editBy = Sender "editor" False, editAuthor = author, editChanged = True}

-- | The status line the ack job writes for issue 7.
unlinked :: Text -> Bool -> Value
unlinked = unlinkedOn 7

unlinkedOn :: Int -> Text -> Bool -> Value
unlinkedOn issue login linkable = object ["issue" .= issue, "login" .= login, "linkable" .= linkable]

-- | The run the daily pass dispatches for an issue.
daily :: Int -> Value
daily n = review n "daily" "" Nothing

-- | An open milestone issue with a report that no posted review has read.
changed :: Int -> Who
changed n = baseWho{whoIssue = n, whoState = emptyState n}
