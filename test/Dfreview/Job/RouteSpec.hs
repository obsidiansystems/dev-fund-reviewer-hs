-- | What the routing job leaves for the workflow's other jobs.
module Dfreview.Job.RouteSpec (spec) where

import Control.Exception (AsyncException (UserInterrupt), toException)
import Data.Aeson (Value (Null), object, toJSON, (.=))
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), getCurrentTime)
import Data.Time.Calendar (fromGregorian)
import Dfreview.Artifact (outputLine)
import Dfreview.Config (Root (..))
import Dfreview.Environment (withVariable)
import Dfreview.Job.Route (dailyRuns, outputJson, readFailure, routeJob)
import Dfreview.StandIn (Call (..), answering, issueComment, milestoneIssue)
import Dfreview.State (withState)
import Dfreview.Trigger (Who (..))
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

  describe "routeJob" $ do
    it "dispatches the review a listed reviewer's /verify asks for, with its comment and its author, and none for someone neither grantee nor listed reviewer" $ do
      let verifying listed = routed "issue_comment" "test/fixtures/events/issue_comment.created.verify.json" (listing listed)
      verifying ["carol-sig"] `shouldReturn` ("runs=" <> outputJson [verify] <> "\nacks=[]\n")
      verifying [] `shouldReturn` "runs=[]\nacks=[]\n"

    it "dispatches the review a delivery report by the grantee set starts" $
      routed "issue_comment" "test/fixtures/events/issue_comment.created.report.json" linking
        `shouldReturn` ("runs=" <> outputJson [byReport] <> "\nacks=[]\n")

    it "dispatches the review a listed reviewer's start label asks for, and none for one added by someone neither grantee nor listed reviewer" $ do
      let labelling listed = routed "issues" "test/fixtures/events/issues.labeled.json" (listing listed)
      labelling ["carol-sig"] `shouldReturn` ("runs=" <> outputJson [byLabel] <> "\nacks=[]\n")
      labelling [] `shouldReturn` "runs=[]\nacks=[]\n"

    it "dispatches the daily pass's review of an issue it can read, past one it cannot, and says that it skipped one" $ do
      now <- getCurrentTime
      routed "schedule" "test/fixtures/events/schedule.json" (dailyPass now)
        `shouldReturn` ("runs=" <> outputJson [daily 7] <> "\nacks=[]\nskipped=true\n")

-- | The job outputs the route writes for an event of this name, whose
-- payload is in this file, as GitHub Actions gives them, with dfreview/run
-- as the start label and GitHub answering as the function says.
routed :: String -> FilePath -> (Call -> (Int, Value)) -> IO Text
routed name event answer =
  withSystemTempDirectory "dfreview-route" $ \dir -> do
    (gh, _) <- answering answer
    let variables =
          [ ("GITHUB_EVENT_NAME", name)
          , ("GITHUB_EVENT_PATH", event)
          , ("GITHUB_OUTPUT", dir </> "output")
          , ("DFREVIEW_APP_SLUG", "dev-fund-reviewer")
          , ("DFREVIEW_LABEL", "dfreview/run")
          ]
    foldr (uncurry withVariable) (routeJob (Root ".") gh) variables
    TIO.readFile (dir </> "output")

-- | The Fund's repository with a reviewers.yml that lists these logins, and
-- issue 90001 without comments. It is titled Milestone 2 and names no
-- proposal, unlike the recorded events' issue, so that no proposal is read.
listing :: [Text] -> Call -> (Int, Value)
listing logins call = case callPath call of
  -- a list is YAML, and JSON is YAML too
  "/canton-foundation/canton-dev-fund/HEAD/.github/dev-fund-reviewer/reviewers.yml" -> (200, object ["reviewers" .= object ["sig" .= [object ["login" .= login] | login <- logins]]])
  "/repos/canton-foundation/canton-dev-fund/issues/90001" -> (200, milestoneIssue (UTCTime (fromGregorian 2026 10 28) 0) 90001 "grantee-one" "")
  "/repos/canton-foundation/canton-dev-fund/issues/90001/comments?per_page=100&page=1" -> (200, toJSON ([] :: [Value]))
  _ -> (404, Null)

-- | The Fund's repository with no lists, and issue 90001, titled Milestone 2,
-- whose bot comment holds a state that links bob-dev to the grant.
linking :: Call -> (Int, Value)
linking call = case callPath call of
  "/repos/canton-foundation/canton-dev-fund/issues/90001" -> (200, milestoneIssue at 90001 "grantee-one" "")
  "/repos/canton-foundation/canton-dev-fund/issues/90001/comments?per_page=100&page=1" -> (200, toJSON [issueComment at 90001 1 "dev-fund-reviewer[bot]" (withState linked "**Status:** Review posted.")])
  _ -> (404, Null)
  where
    at = UTCTime (fromGregorian 2026 10 28) 0
    linked = (emptyState 90001){stateLinked = ["bob-dev"]}

-- | The Fund's repository on the daily pass: no lists, and two open
-- milestone issues that changed now. Issue 8 cannot be read. Issue 7 holds
-- a report by an account a listed reviewer linked to the grant, which
-- changed since the review its bot comment shows.
dailyPass :: UTCTime -> Call -> (Int, Value)
dailyPass now call = case T.stripPrefix "/repos/canton-foundation/canton-dev-fund/issues" (callPath call) of
  Just "/7" -> (200, issue 7)
  Just "/7/comments?per_page=100&page=1" -> (200, toJSON [issueComment now 7 1 "dev-fund-reviewer[bot]" (withState reviewed "**Status:** Review posted.")])
  Just "/8" -> (500, Null)
  Just query
    | "?state=open" `T.isPrefixOf` query -> (200, toJSON [issue 8, issue 7])
  _ -> (404, Null)
  where
    issue n = milestoneIssue now n "grantee-one" "Delivered: https://github.com/acme/widget/releases/tag/v2.0.0 and https://github.com/acme/widget/pull/12."
    reviewed = (emptyState 7){stateReportHash = Just "hash-of-the-posted-review", stateLinked = ["grantee-one"]}

run :: Value
run =
  object
    [ "issue" .= (554 :: Int)
    , "trigger" .= ("report" :: Text)
    , "actor" .= ("a-grantee" :: Text)
    , "comment_id" .= (5052988455 :: Int)
    , "mode" .= ("review" :: Text)
    ]

-- | The run the route dispatches for carol-sig's /verify of the recorded
-- events.
verify :: Value
verify =
  object
    [ "issue" .= (90001 :: Int)
    , "trigger" .= ("command" :: Text)
    , "actor" .= ("carol-sig" :: Text)
    , "comment_id" .= (7000000005 :: Int)
    , "mode" .= ("review" :: Text)
    ]

-- | The run the route dispatches for bob-dev's delivery report of the
-- recorded events.
byReport :: Value
byReport =
  object
    [ "issue" .= (90001 :: Int)
    , "trigger" .= ("report" :: Text)
    , "actor" .= ("bob-dev" :: Text)
    , "comment_id" .= (7000000003 :: Int)
    , "mode" .= ("review" :: Text)
    ]

-- | The run the route dispatches for carol-sig's start label of the
-- recorded events.
byLabel :: Value
byLabel =
  object
    [ "issue" .= (90001 :: Int)
    , "trigger" .= ("label" :: Text)
    , "actor" .= ("carol-sig" :: Text)
    , "comment_id" .= Null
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
