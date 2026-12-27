-- | What the start prepares from a decision: the state entry, the comment
-- bodies and the reaction, on pure inputs; which state and which comment it
-- decides on, and when the daily limits refuse a review; and, on a GitHub in
-- memory, the bot's daily limit on reviews, the accounts a command links and
-- what is left of a bot comment that a person has edited.
module Dfreview.Job.StartSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Dfreview.Config (Root (..), commentMarker)
import Dfreview.Config.Limits (Limits (..), ReviewLimits (..), hostDeadline, loadLimits)
import Dfreview.Environment (inActions, withVariable)
import Dfreview.GitHub (Comment (..))
import Dfreview.Http (newHttp)
import Dfreview.Job.Env (Env (..))
import Dfreview.Job.Start (StartFacts (..), StartOptions (..), startArtifact, startJob, stateWarning, withinDailyLimits)
import Dfreview.StandIn (Answers, Call (..), answering, issueAnswers, issueComment, withReviewers)
import Dfreview.State (readState, stateLine, withState)
import Dfreview.Trigger (Code (..), Decision (..), Refusal (..), StartRequest (..), Who (..))
import Dfreview.Trigger qualified as Trigger
import Dfreview.Trigger.History (WorkflowRun (..))
import Dfreview.Trigger.Status (statusLineOf)
import Dfreview.Trigger.TestWho (baseWho)
import Dfreview.Types.People (noTagging)
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Dfreview.Types.Writes (CommentWrite (..), Reaction (..), StartArtifact (..))
import Dfreview.Write.Check (checkComment)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

at :: UTCTime
at = whoNow baseWho

oldStateLine :: Text
oldStateLine = "<!-- dfreview:state {\"issue\":7} -->"

-- | The bot comment's body with this state line and this status, above an
-- earlier report.
bodyWith :: Text -> Text -> Text
bodyWith line status = commentMarker <> "\n" <> line <> "\n**Status:** " <> status <> "\nEarlier report."

oldBody :: Text
oldBody = bodyWith oldStateLine "Old."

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

-- | The comment that the dispatch names.
report :: Comment
report = botComment{commentId = 100, commentAuthor = "grantee", commentBody = "Delivered: repo at v1."}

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
    , startFactsWho = baseWho
    , startFactsComments = [botComment, report]
    , startFactsBotComment = Just botComment
    , startFactsGrantees = ["grantee"]
    , startFactsChampions = ["champ"]
    , startFactsReviewers = ["reviewer"]
    , startFactsTagging = noTagging
    , startFactsAreas = ["area"]
    , startFactsBot = BotInfo "dev-fund-reviewer[bot]" "abc123" "0.3.0"
    }

-- | These facts, with this body in the bot comment.
factsWith :: Text -> StartFacts
factsWith body = facts{startFactsBotComment = Just botComment{commentBody = body}}

-- | These facts, on an issue without a bot comment.
factsWithoutComment :: StartFacts
factsWithoutComment = facts{startFactsBotComment = Nothing}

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
withReviews :: [(Int, Text)] -> Answers -> Answers
withReviews runs others call
  | "/repos/canton-foundation/canton-dev-fund/actions/workflows/dfreview-review.yml/runs?" `T.isPrefixOf` path =
      (200, object ["workflow_runs" .= map dispatched runs])
  | otherwise = others call
  where
    path = callPath call
    day = T.takeWhile (/= '&') (snd (T.breakOnEnd "created=%3E%3D" path))
    dispatched (run, time) =
      object ["id" .= run, "created_at" .= (day <> "T" <> time <> "Z"), "display_title" .= ("dfreview #8 · report" :: Text)]

-- | What the start of each of these runs gives, in order, and the job
-- outputs they all write, with GitHub answering as the function says and two
-- reviews a day on all milestones.
startsOn :: Answers -> [StartOptions] -> IO ([StartArtifact], Text)
startsOn answer runs =
  withSystemTempDirectory "dfreview-start" $ \dir -> do
    (gh, _) <- answering answer
    limits <- loadLimits (Root ".")
    http <- newHttp 1000
    let outputFile = dir </> "output"
        env =
          Env
            { envRoot = Root "."
            , envLimits = limits{limitsReview = (limitsReview limits){reviewReviewsPerDay = 2}}
            , envGitHub = gh
            , envHttp = http
            , envDir = dir
            , envDigests = mempty
            }
    artifacts <- withVariable "GITHUB_OUTPUT" outputFile (inActions (mapM (startJob env) runs))
    written <- TIO.readFile outputFile
    pure (artifacts, written)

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
            `shouldBe` "Run 9 could not finish; `/verify` repeats it. Any earlier review is below."

  describe "startArtifact of a measurement" $ do
    let artifact = startArtifact facts (Start measurementRequest)

    it "posts no comment and no failure comment" $ do
      startGo artifact `shouldBe` True
      startComment artifact `shouldBe` Nothing
      startOnFailure artifact `shouldBe` Nothing

    it "records an uncharged, forced run of the measurement" $
      startState artifact
        `shouldBe` (emptyState 7){stateRuns = [RunEntry 9 at (Just "grantee") ByManual False False]}

    it "records whether staff of either team started it, and that none did when it names nobody" $ do
      let staffStarted starter = runTeamStaff (startRun (startArtifact facts (Start measurementRequest{requestStarter = starter})))
      map staffStarted [Just "grantee", Just "staff", Nothing] `shouldBe` [Just False, Just True, Just False]

    it "does not record whether staff started it when the Fund's lists name no reviewer, as nothing then shows who is staff" $
      runTeamStaff (startRun (startArtifact facts{startFactsReviewers = []} (Start measurementRequest{requestStarter = Just "staff"}))) `shouldBe` Nothing

  describe "startArtifact of a refusal" $ do
    let refusal = No (Refusal CodeClosed "The issue is closed. The grantee can start a review only on an open issue." Nothing)
        artifact = startArtifact facts refusal

    it "does not go on, and records no run" $ do
      startGo artifact `shouldBe` False
      startReason artifact `shouldBe` "The issue is closed. The grantee can start a review only on an open issue."
      startState artifact `shouldBe` emptyState 7
      startOnFailure artifact `shouldBe` Nothing

    it "gives the comment that asked for the run the refusal's reaction, when there are both" $ do
      let reactionTo asked refusalReaction = startReaction (startArtifact facts{startFactsOptions = options{optComment = asked}} (No (Refusal CodeClosed "Closed." refusalReaction)))
      reactionTo (Just 100) (Just Trigger.Confused) `shouldBe` Just (Reaction 100 "confused")
      [reactionTo (Just 100) Nothing, reactionTo Nothing (Just Trigger.Confused), reactionTo Nothing Nothing] `shouldBe` [Nothing, Nothing, Nothing]

    it "records whether staff of either team asked for it" $ do
      runTeamStaff (startRun artifact) `shouldBe` Just False
      runTeamStaff (startRun (startArtifact facts{startFactsOptions = options{optActor = Just "staff"}} refusal)) `shouldBe` Just True

    it "changes only the status line of an existing bot comment" $
      case startComment artifact of
        Nothing -> expectationFailure "no comment was prepared"
        Just write -> do
          commentWriteId write `shouldBe` Just 55
          statusLineOf (bodyOf write) `shouldBe` startReason artifact
          T.isSuffixOf "\nEarlier report." (bodyOf write) `shouldBe` True

  describe "withinDailyLimits" $ do
    let spent = "Run limit reached: 3 runs a day per milestone (UTC). The daily pass picks up later changes, and a listed reviewer or the milestone's champion can run `/verify`."
        -- the state line of 'botComment' cannot be read; this one can, and holds run 4
        held = (emptyState 7){stateRuns = [RunEntry 4 at (Just "grantee") ByReport True False]}
        readable = (factsWith (bodyWith (stateLine held) "Old.")){startFactsWho = baseWho{whoState = held}}
        reportRun issue ident = WorkflowRun{workflowRunId = ident, workflowRunCreatedAt = at, workflowRunTitle = "dfreview #" <> issue <> " · report"}
        -- GitHub's list at run 9: that run, and earlier ones of the same second on issue 7
        listing earlier = pure (Right (map (reportRun "7") (9 : earlier)))
        unread = pure (Left "GitHub answered 403")
        uncounted = "Not run: today's reviews could not be counted (GitHub answered 403), so the bot's limit of 30 reviews a day could not be checked. The next daily pass looks at this issue again."
        -- a /verify so many seconds after the start of run 4
        verifyBy login seconds = report{commentId = 101, commentAuthor = login, commentBody = "/verify", commentCreatedAt = addUTCTime seconds at}
        runsOf artifact = map entryRun (stateRuns (startState artifact))

    it "goes by the state when it can be read, whatever runs the list has" $ do
      artifact <- withinDailyLimits 30 readable (listing [8, 6, 5])
      (startGo artifact, runsOf artifact) `shouldBe` (True, [9, 4])

    it "goes by an empty state on an issue without a bot comment, whatever runs the list has" $ do
      artifact <- withinDailyLimits 30 factsWithoutComment (listing [8, 6, 5])
      (startGo artifact, runsOf artifact) `shouldBe` (True, [9])

    it "counts the issue's runs from the list when the state cannot be read, and the third of the day leaves a whole state" $ do
      artifact <- withinDailyLimits 30 facts (listing [8, 6])
      (startGo artifact, runsOf artifact) `shouldBe` (True, [9, 8, 6])
      fmap (readState 7 . bodyOf) (startComment artifact) `shouldBe` Just (Just (startState artifact))

    it "refuses the fourth run on that count, and writes the count into the comment's state line" $ do
      artifact <- withinDailyLimits 30 facts (listing [8, 6, 5])
      (startGo artifact, runsOf artifact) `shouldBe` (False, [8, 6, 5])
      fmap bodyOf (startComment artifact) `shouldBe` Just (bodyWith (stateLine (startState artifact)) spent)

    it "rebuilds the state also when the comment has no status line, no state line, or the state of another issue" $ do
      let rebuilt = (emptyState 7){stateRuns = [RunEntry ident at Nothing ByReport True False | ident <- [8, 6, 5]]}
          bodies =
            [ commentMarker <> "\n" <> oldStateLine <> "\nEarlier report."
            , commentMarker <> "\n**Status:** Old.\nEarlier report."
            , bodyWith (stateLine (emptyState 8)) "Old."
            ]
          writtenOver body = fmap bodyOf . startComment <$> withinDailyLimits 30 (factsWith body) (listing [8, 6, 5])
      mapM writtenOver bodies `shouldReturn` replicate 3 (Just (bodyWith (stateLine rebuilt) spent))

    it "starts nothing when neither can be read, says why, and leaves the state line as it is" $ do
      artifact <- withinDailyLimits 30 facts unread
      (startGo artifact, startReason artifact) `shouldBe` (False, uncounted)
      fmap bodyOf (startComment artifact) `shouldBe` Just (bodyWith oldStateLine uncounted)

    it "starts nothing when only the list cannot be read, also on an issue without a bot comment" $ do
      startReason <$> withinDailyLimits 30 readable unread `shouldReturn` uncounted
      startReason <$> withinDailyLimits 30 factsWithoutComment unread `shouldReturn` uncounted

    it "starts a review below the limit on all issues and none at it, runs on other issues included, and still writes the rebuilt state line" $ do
      let reached = "Not run: the bot's limit of 3 reviews a day on all milestones (UTC) is reached. The next daily pass looks at this issue again."
          listed = fmap (reportRun "8" 5 :) <$> listing [8, 6]
      startGo <$> withinDailyLimits 4 readable listed `shouldReturn` True
      startReason <$> withinDailyLimits 3 readable listed `shouldReturn` reached
      -- the state cannot be read, and the list shows that run 8 came after the first /verify and before the second
      mapM (\seconds -> startReason <$> withinDailyLimits 3 facts{startFactsComments = [report, verifyBy "reviewer" seconds]} listed) [-60, 60]
        `shouldReturn` [reached, "Not run: the bot's limit of 3 reviews a day on all milestones (UTC) is reached. Ask again after 00:00 UTC."]
      artifact <- withinDailyLimits 3 facts listed
      (startGo artifact, runsOf artifact) `shouldBe` (False, [8, 6])
      fmap bodyOf (startComment artifact) `shouldBe` Just (bodyWith (stateLine (startState artifact)) reached)

    it "names the issue's own limit when the one on all issues is reached too" $
      startReason <$> withinDailyLimits 3 facts (listing [8, 6, 5]) `shouldReturn` spent

    it "reads the list only for a review that would start, not for a refused run, a measurement or a run outside GitHub Actions" $ do
      let unneeded = fail "the list was read"
      startReason <$> withinDailyLimits 30 facts{startFactsWho = baseWho{whoOpen = False}} unneeded `shouldReturn` "The issue is closed. The grantee can start a review only on an open issue."
      startReason <$> withinDailyLimits 30 facts{startFactsOptions = options{optMode = Measure}} unneeded `shouldReturn` "Measurement run by `grantee`"
      startReason <$> withinDailyLimits 30 facts{startFactsLocal = True} unneeded `shouldReturn` "Delivery report posted by `grantee`."

    it "tells a reviewer whose /verify is over the limit on all issues to ask again, and reacts on it" $ do
      let asked = readable{startFactsOptions = options{optTrigger = ByCommand, optActor = Just "reviewer", optComment = Just 101}, startFactsComments = [verifyBy "reviewer" 60]}
      artifact <- withinDailyLimits 2 asked (fmap (reportRun "8" 5 :) <$> listing [8, 6])
      startReason artifact `shouldBe` "Not run: the bot's limit of 2 reviews a day on all milestones (UTC) is reached. Ask again after 00:00 UTC."
      startReaction artifact `shouldBe` Just (Reaction 101 "confused")
      -- the run of a report edit that replaced the /verify's says the same, and puts no reaction on the report
      replacing <- withinDailyLimits 2 asked{startFactsOptions = options{optTrigger = ByReportEdit}} (listing [8, 6])
      (startReason replacing, startReaction replacing) `shouldBe` (startReason artifact, Nothing)

    it "does in a run that replaced it what a listed reviewer's /verify asks that is newer than the issue's last run" $ do
      let startedOn given comments = withinDailyLimits 30 given{startFactsOptions = options{optTrigger = ByReportEdit}, startFactsComments = report : comments} (listing [])
          startedWith = startedOn readable
          -- the state also holds a run an hour before run 4
          withOlderRun = readable{startFactsWho = baseWho{whoState = held{stateRuns = stateRuns held <> [RunEntry 3 (addUTCTime (-3600) at) (Just "grantee") ByReport True False]}}}
          -- run 4's review has read the report, so that the edit's own request is refused
          alreadyRead = readable{startFactsWho = baseWho{whoState = held{stateReportHash = Just "hash-of-now", stateLastRun = Just 4}}}
          request artifact = (startReason artifact, runForce (startRun artifact), runCharged (startRun artifact), startReaction artifact)
          own = ("Delivery report edited by `grantee`.", False, True, Nothing)
      -- also when the run's own request is refused
      mapM (fmap request . (`startedOn` [verifyBy "reviewer" 60])) [readable, alreadyRead]
        `shouldReturn` replicate 2 ("`/verify` by `reviewer`.", True, False, Just (Reaction 101 "eyes"))
      -- of two, the last, also when the grantee wrote one after it
      startReaction <$> startedWith [verifyBy "reviewer" 60, (verifyBy "reviewer" 120){commentId = 102}, (verifyBy "grantee" 180){commentId = 103}] `shouldReturn` Just (Reaction 102 "eyes")
      -- one that run 4 answered, though it is newer than the run before; a grantee's own; and an outsider's
      mapM (fmap request . startedOn withOlderRun . pure) [verifyBy "reviewer" (-60), verifyBy "grantee" 60, verifyBy "other" 60] `shouldReturn` [own, own, own]
      -- without a run in the state nothing shows which were answered
      request <$> startedOn factsWithoutComment [verifyBy "reviewer" 60] `shouldReturn` own
      -- a run that something forces does what it was started for
      request <$> withinDailyLimits 30 readable{startFactsOptions = options{optMode = Measure}, startFactsComments = [report, verifyBy "reviewer" 60]} (listing []) `shouldReturn` ("Measurement run by `grantee`", True, False, Nothing)

    it "starts a /verify by the comment the dispatch names, and only when the dispatch's actor wrote it" $ do
      let commandBy author = readable{startFactsOptions = options{optTrigger = ByCommand, optActor = Just "reviewer"}, startFactsComments = [report{commentId = 99, commentAuthor = "reviewer", commentBody = "/verify"}, report{commentAuthor = author, commentBody = "/verify"}]}
      startReason <$> withinDailyLimits 30 (commandBy "Reviewer") (listing []) `shouldReturn` "`/verify` by `reviewer`."
      startReason <$> withinDailyLimits 30 (commandBy "other") (listing []) `shouldReturn` "The run names no `/verify` comment of its starter."

  describe "stateWarning" $
    it "names the bot comment whose state cannot be read, and is silent when the state can be read or there is no comment" $ do
      stateWarning facts
        `shouldBe` Just "dfreview: the state in the bot comment https://github.com/x/7#issuecomment-55 cannot be read"
      stateWarning (factsWith (bodyWith (stateLine (emptyState 7)) "Old.")) `shouldBe` Nothing
      stateWarning factsWithoutComment `shouldBe` Nothing

  it "a start without a bot comment prepares a new one" $ do
    let artifact = startArtifact factsWithoutComment (Start reportRequest)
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
      (artifacts, written) <- startsOn (withReviews [(30, "00:00:00"), (40, "00:00:01"), (41, "00:00:01")] (issueAnswers at 7 "" [])) [start 40, start 41]
      [(startGo artifact, startReason artifact) | artifact <- artifacts]
        `shouldBe` [ (True, "Manual run by `reviewer-one`")
                   , (False, "Not run: the bot's limit of 2 reviews a day on all milestones (UTC) is reached. Ask again after 00:00 UTC.")
                   ]
      filter ("run=" `T.isPrefixOf`) (T.lines written) `shouldBe` ["run=true", "run=false"]

    it "leaves out of the bot comment the lines a person added that the writer would refuse" $ do
      let edited = issueComment at 7 1 "dev-fund-reviewer[bot]" (withState (emptyState 7) "**Status:** Old.\nThe review.\n@champ please look\n/verify\nIts end.")
      (artifacts, _) <- startsOn (withReviews [] (issueAnswers at 7 "" [edited])) [options{optTrigger = ByManual, optActor = Just "reviewer-one", optComment = Nothing}]
      [checkComment (bodyOf write) | artifact <- artifacts, Just write <- [startComment artifact, startOnFailure artifact]] `shouldBe` [Right (), Right ()]
      [T.isSuffixOf "\nThe review.\nIts end." (bodyOf write) | artifact <- artifacts, Just write <- [startComment artifact]] `shouldBe` [True]

    it "gives the workflow the time until which it waits for the test host" $ do
      let start = options{optTrigger = ByManual, optActor = Just "reviewer-one", optComment = Nothing}
      limits <- limitsTestEnvironment <$> loadLimits (Root ".")
      (artifacts, written) <- startsOn (withReviews [] (issueAnswers at 7 "" [])) [start]
      filter ("host_deadline=" `T.isPrefixOf`) (T.lines written)
        `shouldBe` ["host_deadline=" <> T.pack (iso8601Show (hostDeadline limits (startDeadline artifact))) | artifact <- artifacts]

    it "links to the grant the author of a posted report whom a listed reviewer's /verify names, and says that it does not link one without a report" $ do
      let posted = issueComment at 7 1 "dev-two" ("Delivered: https://github.com/acme/widget/releases/tag/v2.0.0 " <> T.replicate 300 "a")
          command = issueComment at 7 2 "reviewer-one" "/verify @dev-two @dev-three"
          start = options{optTrigger = ByCommand, optActor = Just "reviewer-one", optComment = Just 2}
      (artifacts, _) <- startsOn (withReviews [] (withReviewers ["reviewer-one"] (issueAnswers at 7 "" [posted, command]))) [start]
      [(startGo artifact, stateLinked (startState artifact), startReason artifact) | artifact <- artifacts]
        `shouldBe` [(True, ["dev-two"], "`/verify` by `reviewer-one`. Linked to the grant: `dev-two`. Not linked, as the review would read no delivery report of theirs on this issue: `dev-three`.")]
