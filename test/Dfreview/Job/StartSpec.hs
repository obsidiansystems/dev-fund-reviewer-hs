-- | What the start prepares from a decision: the state entry, the comment
-- bodies and the reaction, on pure inputs; and, on a GitHub in memory, the
-- bot's daily limit on reviews and the accounts a command links.
module Dfreview.Job.StartSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), addUTCTime)
import Data.Time.Calendar (fromGregorian)
import Dfreview.Config (Root (..), commentMarker)
import Dfreview.Config.Limits (Limits (..), ReviewLimits (..), loadLimits)
import Dfreview.Environment (inActions)
import Dfreview.GitHub (Comment (..))
import Dfreview.Http (newHttp)
import Dfreview.Job.Env (Env (..))
import Dfreview.Job.Start (StartFacts (..), StartOptions (..), startArtifact, startJob)
import Dfreview.StandIn (Call (..), answering, issueAnswers, issueComment, withReviewers)
import Dfreview.Trigger (Code (..), Decision (..), Refusal (..), StartRequest (..))
import Dfreview.Trigger qualified as Trigger
import Dfreview.Trigger.Status (statusLineOf)
import Dfreview.Types.People (noTagging)
import Dfreview.Types.Run (BotInfo (..), Mode (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Dfreview.Types.Writes (CommentWrite (..), Reaction (..), StartArtifact (..))
import Dfreview.Write.Check (checkComment)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

at :: UTCTime
at = UTCTime (fromGregorian 2026 10 28) (fromRational (12 * 3600))

oldStateLine :: Text
oldStateLine = "<!-- dfreview:state {\"issue\":7} -->"

oldBody :: Text
oldBody = commentMarker <> "\n" <> oldStateLine <> "\n**Status:** Old.\nEarlier report."

botComment :: Comment
botComment =
  Comment
    { commentId = 55
    , commentAuthor = "dev-fund-reviewer[bot]"
    , commentBody = oldBody
    , commentCreatedAt = at
    , commentUpdatedAt = at
    , commentUrl = "https://github.com/x/7#issuecomment-55"
    , commentNodeId = ""
    }

options :: StartOptions
options =
  StartOptions
    { optIssue = 7
    , optTrigger = ByReport
    , optActor = Just "grantee"
    , optComment = Just 100
    , optMode = Review
    , optRunId = 9
    , optRunAttempt = 1
    , optAppSlug = "dev-fund-reviewer"
    , optAsOf = Nothing
    }

facts :: StartFacts
facts =
  StartFacts
    { startFactsOptions = options
    , startFactsAt = at
    , startFactsLocal = False
    , startFactsReviewMinutes = 120
    , startFactsBotComment = Just botComment
    , startFactsState = emptyState 7
    , startFactsGrantees = ["grantee"]
    , startFactsChampions = ["champ"]
    , startFactsReviewers = ["reviewer"]
    , startFactsTagging = noTagging
    , startFactsAreas = ["area"]
    , startFactsBot = BotInfo "dev-fund-reviewer[bot]" "abc123" "0.3.0"
    , startFactsRunUrl = Just "https://github.com/canton-foundation/canton-dev-fund/actions/runs/9"
    }

reportRequest :: StartRequest
reportRequest =
  StartRequest
    { requestTrigger = ByReport
    , requestStarter = Just "grantee"
    , requestCharged = True
    , requestForce = False
    , requestCommentId = Just 100
    , requestLink = ["linked"]
    , requestReaction = Nothing
    , requestMode = Review
    , requestReason = "Delivery report posted by `grantee`."
    }

measurementRequest :: StartRequest
measurementRequest =
  StartRequest
    { requestTrigger = ByManual
    , requestStarter = Just "grantee"
    , requestCharged = False
    , requestForce = True
    , requestCommentId = Nothing
    , requestLink = []
    , requestReaction = Nothing
    , requestMode = Measure
    , requestReason = "Measurement run by `grantee`"
    }

bodyOf :: CommentWrite -> Text
bodyOf write = commentWriteBody write

-- | What GitHub answers when these reviews were dispatched on the day the
-- start asks about, each by its run id and its time: their list, and the
-- given answer to every other request.
withReviews :: [(Int, Text)] -> (Call -> (Int, Value)) -> Call -> (Int, Value)
withReviews runs others call
  | "/repos/canton-foundation/canton-dev-fund/actions/workflows/dfreview-review.yml/runs?" `T.isPrefixOf` path = (200, object ["workflow_runs" .= map dispatched runs])
  | otherwise = others call
  where
    path = callPath call
    day = T.takeWhile (/= '&') (snd (T.breakOnEnd "created=%3E%3D" path))
    dispatched (run, time) = object ["id" .= run, "created_at" .= (day <> "T" <> time <> "Z")]

-- | What the start of each of these runs gives, in order, with GitHub
-- answering as the function says and two reviews a day on all milestones.
startsOn :: (Call -> (Int, Value)) -> [StartOptions] -> IO [StartArtifact]
startsOn answer runs =
  withSystemTempDirectory "dfreview-start" $ \dir -> do
    (gh, _) <- answering answer
    limits <- loadLimits (Root ".")
    http <- newHttp 1000
    let env =
          Env
            { envRoot = Root "."
            , envLimits = limits{limitsReview = (limitsReview limits){reviewReviewsPerDay = 2}}
            , envGitHub = gh
            , envHttp = http
            , envDir = dir
            , envDigests = mempty
            }
    inActions (mapM (startJob env) runs)

spec :: Spec
spec = do
  describe "startArtifact of a start" $ do
    let artifact = startArtifact facts (Start reportRequest)

    it "goes on, and records a charged run" $ do
      startGo artifact `shouldBe` True
      startReason artifact `shouldBe` "Delivery report posted by `grantee`."
      startState artifact
        `shouldBe` (emptyState 7){stateRuns = [RunEntry 9 at (Just "grantee") ByReport True False], stateLinked = ["linked"]}

    it "adds the linked logins to the grantee list" $
      startGrantees artifact `shouldBe` ["grantee", "linked"]

    it "runs the review for the configured minutes" $
      startDeadline artifact `shouldBe` addUTCTime (120 * 60) at

    it "posts the new status line on the bot comment, with the earlier report below" $ do
      case startComment artifact of
        Nothing -> expectationFailure "no comment was prepared"
        Just write -> do
          commentWriteId write `shouldBe` Just 55
          let body = bodyOf write
              ls = T.lines body
          take 1 ls `shouldBe` [commentMarker]
          case drop 1 ls of
            (state : _) -> T.isPrefixOf "<!-- dfreview:state " state `shouldBe` True
            [] -> expectationFailure "no state line"
          statusLineOf body
            `shouldBe` "Review started by `grantee` (delivery report) at 2026-10-28 12:00 UTC, run [9](https://github.com/canton-foundation/canton-dev-fund/actions/runs/9)."
          T.isSuffixOf "\nEarlier report." body `shouldBe` True
          length [() | line <- ls, T.isPrefixOf "<!-- dfreview:state " line] `shouldBe` 1

    it "reacts on the starting comment when the decision names a reaction" $
      startReaction (startArtifact facts (Start reportRequest{requestReaction = Just Trigger.Eyes}))
        `shouldBe` Just (Reaction 100 "eyes")

    it "prepares the failure comment with the run refunded and its own status line" $
      case startOnFailure artifact of
        Nothing -> expectationFailure "no failure comment was prepared"
        Just write -> do
          commentWriteId write `shouldBe` Just 55
          statusLineOf (bodyOf write)
            `shouldBe` "The latest run (9) could not finish. An earlier review, if any, stays below."

  describe "startArtifact of a measurement" $ do
    let artifact = startArtifact facts (Start measurementRequest)

    it "posts no comment and no failure comment" $ do
      startGo artifact `shouldBe` True
      startComment artifact `shouldBe` Nothing
      startOnFailure artifact `shouldBe` Nothing

    it "records an uncharged, forced run of the measurement" $
      startState artifact
        `shouldBe` (emptyState 7){stateRuns = [RunEntry 9 at (Just "grantee") ByManual False False]}

  describe "startArtifact of a refusal" $ do
    let refusal = No (Refusal CodeClosed "The issue is closed. The grantee can start a review only on an open issue." Nothing)
        artifact = startArtifact facts refusal

    it "does not go on, and records no run" $ do
      startGo artifact `shouldBe` False
      startReason artifact `shouldBe` "The issue is closed. The grantee can start a review only on an open issue."
      startState artifact `shouldBe` emptyState 7
      startOnFailure artifact `shouldBe` Nothing

    it "changes only the status line of an existing bot comment" $
      case startComment artifact of
        Nothing -> expectationFailure "no comment was prepared"
        Just write -> do
          commentWriteId write `shouldBe` Just 55
          statusLineOf (bodyOf write) `shouldBe` startReason artifact
          T.isSuffixOf "\nEarlier report." (bodyOf write) `shouldBe` True

  it "a start without a bot comment prepares a new one" $ do
    let artifact = startArtifact (facts{startFactsBotComment = Nothing}) (Start reportRequest)
    case startComment artifact of
      Nothing -> expectationFailure "no comment was prepared"
      Just write -> commentWriteId write `shouldBe` Nothing

  describe "startArtifact on an earlier review that nearly fills a comment" $ do
    let passed = "- `256042` **A package link.** The package is on crates.io. MS-EVIDENCE, a tool rule"
        review = replicate 750 passed <> ["", "**Counts per verdict:** Met 1.", "", "<sub>To mark a line wrong, comment `/wrong <id>` on this issue.</sub>"]
        -- a bot comment of 63,915 characters, which the writer takes; with a status line it is over 64,000
        long = botComment{commentBody = T.intercalate "\n" (commentMarker : oldStateLine : review)}
        started = startArtifact facts{startFactsBotComment = Just long} (Start reportRequest)
        closed = Refusal{refusalCode = CodeClosed, refusalReason = "The issue is closed. The grantee can start a review only on an open issue.", refusalReaction = Nothing}
        refused = startArtifact facts{startFactsBotComment = Just long} (No closed)

    it "cuts it, so that the writer takes the new comment, the failure comment and a refusal's line" $ do
      fmap (checkComment . bodyOf) (startComment started) `shouldBe` Just (Right ())
      fmap (checkComment . bodyOf) (startOnFailure started) `shouldBe` Just (Right ())
      fmap (checkComment . bodyOf) (startComment refused) `shouldBe` Just (Right ())
      fmap (statusLineOf . bodyOf) (startComment started)
        `shouldBe` Just "Review started by `grantee` (delivery report) at 2026-10-28 12:00 UTC, run [9](https://github.com/canton-foundation/canton-dev-fund/actions/runs/9)."

  describe "startJob" $ do
    it "says why a review does not go when the day's reviews are used up, and lets go the one dispatched just before it" $ do
      let start n = options{optTrigger = ByManual, optActor = Just "reviewer-one", optComment = Nothing, optRunId = n}
      artifacts <- startsOn (withReviews [(30, "00:00:00"), (40, "00:00:01"), (41, "00:00:01")] (issueAnswers at 7 [])) [start 40, start 41]
      [(startGo artifact, startReason artifact) | artifact <- artifacts]
        `shouldBe` [ (True, "Manual run by `reviewer-one`")
                   , (False, "Not run: the bot's limit of 2 reviews a day on all milestones (UTC) is reached. The next daily pass looks at this issue again.")
                   ]

    it "links to the grant the author of a posted report whom a listed reviewer's /verify names, and says that it does not link one without a report" $ do
      let report = issueComment at 7 1 "dev-two" ("Delivered: https://github.com/acme/widget/releases/tag/v2.0.0 " <> T.replicate 300 "a")
          command = issueComment at 7 2 "reviewer-one" "/verify @dev-two @dev-three"
          start = options{optTrigger = ByCommand, optActor = Just "reviewer-one", optComment = Just 2}
      artifacts <- startsOn (withReviews [] (withReviewers ["reviewer-one"] (issueAnswers at 7 [report, command]))) [start]
      [(startGo artifact, stateLinked (startState artifact), startReason artifact) | artifact <- artifacts]
        `shouldBe` [(True, ["dev-two"], "`/verify` by `reviewer-one`. Linked to the grant: `dev-two`. Not linked, as the review would read no delivery report of theirs on this issue: `dev-three`.")]
