-- | The review workflow's start job: it decides whether the run that was
-- dispatched goes on, and writes @start.json@.
--
-- The start does not trust the dispatch: it reads the issue, its comments,
-- the bot's state, the Fund's lists and the grantee set again, and decides
-- again who the starter is to the grant and whether they may start, with
-- the same pure rule the routing used ('Dfreview.Trigger.redecide'). When
-- the state cannot be read, it is rebuilt for a review that would start,
-- from GitHub's list of the day's runs ('Dfreview.Trigger.History'). A run
-- that starts counts itself on the state, sets the review's deadline, and
-- leaves the writer the bot comment's new status line, the comment to post
-- if the run fails, and the reaction the starting comment gets. A comment
-- that the new lines make too long for GitHub is cut as the verify job cuts
-- its own. A review that would start is also held to the bot's daily limit
-- on reviews of all issues ('Dfreview.Trigger.History').
module Dfreview.Job.Start
  ( StartOptions (..)
  , StartFacts (..)
  , startArtifact
  , withinDailyLimits
  , stateWarning
  , startJob
  ) where

import Control.Monad (mfilter)
import Data.List (find)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Dfreview.Artifact (inGitHubActions, writeOutput)
import Dfreview.Artifact qualified as Artifact
import Dfreview.Config (toolVersion)
import Dfreview.Config.Limits (Limits (..), ReviewLimits (..), hostDeadline, minutesAfter)
import Dfreview.GitHub (Comment (..))
import Dfreview.Job.Env (Env (..), writeResult)
import Dfreview.Job.Route (startLine)
import Dfreview.Post.Render (cutToFit)
import Dfreview.State (readState, recordRun, refundRun)
import Dfreview.Trigger (Code (..), Decision (..), Refusal (..), StartRequest (..), reactionWord, redecide, refusedReaction)
import Dfreview.Trigger qualified as Trigger
import Dfreview.Trigger.Decision (refuse)
import Dfreview.Trigger.Facts (FactOptions (..), Facts (..), Who (..), botLoginFor, proposalAreas, readFacts)
import Dfreview.Trigger.History (WorkflowRun, capRefusal, dispatchedBefore, readRunsOfDay, rebuiltState)
import Dfreview.Trigger.Status (statusLine, statusLineOf, withStatusAndState, withStatusLine)
import Dfreview.Types.People (FundLists (..), Tagging (..))
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..))
import Dfreview.Types.Writes (CommentWrite (..), Reaction (..), StartArtifact (..))
import System.Environment (lookupEnv)
import System.IO (stderr)

-- | What the workflow gives the start: the issue, what the dispatch says
-- started the run, and the run itself.
data StartOptions = StartOptions
  { optIssue :: Int
  , optTrigger :: Trigger
  , optActor :: Maybe Text
  -- ^ Who the dispatch names as the starter; nobody for the daily pass.
  , optComment :: Maybe Int
  -- ^ The comment that started the run, which gets the reaction.
  , optMode :: Mode
  , optRunId :: Int
  , optRunAttempt :: Int
  , optAppSlug :: Text
  , optAsOf :: Maybe UTCTime
  -- ^ For a measurement of a past milestone: the review sees the issue only
  -- up to this time.
  }

-- | Everything the decision and the pure 'startArtifact' need, read by
-- 'startJob'.
data StartFacts = StartFacts
  { startFactsOptions :: StartOptions
  , startFactsAt :: UTCTime
  , startFactsLocal :: Bool
  -- ^ The run is outside GitHub Actions, so it has no page to link.
  , startFactsReviewMinutes :: Int
  , startFactsWho :: Who
  -- ^ Who is who on the issue and the bot's state on it, as the decision
  -- takes them.
  , startFactsComments :: [Comment]
  -- ^ The issue's comments, with the one the dispatch names.
  , startFactsBotComment :: Maybe Comment
  -- ^ The bot comment, without the lines the writer would refuse, which a
  -- person added to it.
  , startFactsGrantees :: [Text]
  , startFactsChampions :: [Text]
  , startFactsReviewers :: [Text]
  , startFactsTagging :: Tagging
  , startFactsAreas :: [Text]
  , startFactsBot :: BotInfo
  }

-- | Read the world, decide the run, and write @start.json@ with its
-- outputs.
startJob :: Env -> StartOptions -> IO StartArtifact
startJob env options = do
  now <- getCurrentTime
  local <- not <$> inGitHubActions
  slug <- appSlug (optAppSlug options)
  label <- environment "DFREVIEW_LABEL" ""
  commit <- environment "DFREVIEW_TOOL_COMMIT" ""
  let botLogin = botLoginFor slug
      factOptions =
        FactOptions
          { factIssue = optIssue options
          , factBotLogin = botLogin
          , factStartLabel = label
          , factNow = now
          , factAsOf = optAsOf options
          , factMode = optMode options
          , factRunsPerDay = reviewRunsPerDay (limitsReview (envLimits env))
          }
  facts <- readFacts (envRoot env) (envGitHub env) factOptions
  let tagging = listsTagging (factsLists facts)
  areas <- proposalAreas (envGitHub env) (factsSpec facts) tagging
  let startFacts =
        StartFacts
          { startFactsOptions = options
          , startFactsAt = now
          , startFactsLocal = local
          , startFactsReviewMinutes = reviewMinutes (limitsReview (envLimits env))
          , startFactsWho = factsWho facts
          , startFactsComments = factsComments facts
          , startFactsBotComment = factsBotComment facts
          , startFactsGrantees = factsGrantees facts
          , startFactsChampions = factsChampions facts
          , startFactsReviewers = factsReviewers facts
          , startFactsTagging = tagging
          , startFactsAreas = areas
          , startFactsBot = BotInfo{botLogin = botLogin, botCommit = commit, botVersion = toolVersion}
          }
      cap = reviewReviewsPerDay (limitsReview (envLimits env))
  mapM_ (TIO.hPutStrLn stderr) (stateWarning startFacts)
  artifact <- withinDailyLimits cap startFacts (readRunsOfDay (envGitHub env) now)
  TIO.hPutStrLn stderr (startLine (optIssue options) (startGo artifact) (startReason artifact))
  _digest <- writeResult env Artifact.Start artifact
  writeOutput "run" (if startGo artifact then "true" else "false")
  writeOutput "mode" (modeWord (runMode (startRun artifact)))
  writeOutput "host_deadline" (T.pack (iso8601Show (hostDeadline (limitsTestEnvironment (envLimits env)) (startDeadline artifact))))
  pure artifact

-- | What the start writes, with a review that would start held to both daily
-- limits: the grantee's on the issue and the bot's on all issues. It takes
-- the bot's limit, the facts, and the read of GitHub's list of the day's
-- runs. The list is read only for a review that would start: a measurement
-- is held to no limit, and a run outside GitHub Actions has no run history
-- to read. The decision is then made again, since the issue's state may be
-- one rebuilt from the list. When the list cannot be read, no review starts,
-- and a state line that cannot be read stays as it is, since an empty state
-- would count as no runs.
withinDailyLimits :: Int -> StartFacts -> IO (Either Text [WorkflowRun]) -> IO StartArtifact
withinDailyLimits cap facts readRuns = case decideStart facts of
  Start request
    | not (startFactsLocal facts)
    , requestMode request == Review -> do
        listed <- readRuns
        let before = dispatchedBefore (startFactsAt facts) (optRunId options) <$> listed
            known = either (const facts) (withRebuiltState facts) before
        pure . startArtifact known $ case decideStart known of
          Start admitted
            | Just why <- capRefusal (requestTrigger admitted) cap (length <$> before) ->
                -- the reaction goes on the comment that the dispatch names
                refuse CodeCapped why (refusedReaction (optTrigger options))
          decided -> decided
  decided -> pure (startArtifact facts decided)
  where
    options = startFactsOptions facts

-- | The start's own decision on the run that the dispatch names. A run that
-- nothing forces does what the last @/verify@ of a listed reviewer asks that
-- no run has answered: GitHub cancels a run that waits for the issue when a
-- newer one is dispatched. When the run of that @/verify@ still waits behind
-- this one, the review is made twice, and no @/verify@ is lost.
decideStart :: StartFacts -> Decision
decideStart StartFacts{startFactsOptions = options, startFactsWho = who, startFactsComments = comments}
  | forced own = own
  | otherwise = fromMaybe own (find forced (map asked (reverse unanswered)))
  where
    StartOptions{optTrigger = trigger, optActor = actor, optComment = asking, optMode = mode} = options
    own = redecide who trigger actor (startingComment actor comments asking) mode
    forced = \case
      Start request -> requestForce request
      _ -> False
    asked command = redecide who ByCommand (Just (commentAuthor command)) (Just (commentId command, commentBody command)) Review
    -- the state holds the run of every review that started, and an empty one,
    -- as after the bot comment was deleted, does not tell what was answered
    unanswered = case stateRuns (whoState who) of
      [] -> []
      runs -> [written | written <- comments, all ((< commentCreatedAt written) . entryAt) runs]

-- | The facts with a state rebuilt from the issue's runs among these, when
-- the bot comment's cannot be read. The comment gets the new state line, so
-- that the next run reads a whole state again, also when this one is
-- refused. An issue without a bot comment keeps its empty state: no review
-- goes on before its start's comment is there. A comment that was deleted
-- is not told apart from one that was never posted.
withRebuiltState :: StartFacts -> [WorkflowRun] -> StartFacts
withRebuiltState facts runs = case unreadComment facts of
  Just comment -> facts{startFactsWho = (startFactsWho facts){whoState = state}, startFactsBotComment = Just (withLine comment)}
  Nothing -> facts
  where
    state = rebuiltState (optIssue (startFactsOptions facts)) runs
    withLine comment = comment{commentBody = withStatusAndState state (statusLineOf (commentBody comment)) (commentBody comment)}

-- | The line for the job's log when the bot comment's state cannot be read.
stateWarning :: StartFacts -> Maybe Text
stateWarning facts = warning <$> unreadComment facts
  where
    warning comment = "dfreview: the state in the bot comment " <> commentUrl comment <> " cannot be read"

-- | The bot comment, when its state cannot be read.
unreadComment :: StartFacts -> Maybe Comment
unreadComment facts = mfilter (isNothing . readState issue . commentBody) (startFactsBotComment facts)
  where
    issue = optIssue (startFactsOptions facts)

-- | The comment the dispatch names, when its author is the dispatch's
-- actor: a command of someone else is no command of this run.
startingComment :: Maybe Text -> [Comment] -> Maybe Int -> Maybe (Int, Text)
startingComment actor comments wanted = do
  login <- actor
  cid <- wanted
  comment <- find ((== cid) . commentId) comments
  if T.toLower login == T.toLower (commentAuthor comment)
    then Just (commentId comment, commentBody comment)
    else Nothing

-- | The App's slug: the option, else @DFREVIEW_APP_SLUG@, else the default.
appSlug :: Text -> IO Text
appSlug given
  | not (T.null given) = pure given
  | otherwise = do
      fromEnvironment <- environment "DFREVIEW_APP_SLUG" ""
      pure (if T.null fromEnvironment then "dev-fund-reviewer" else fromEnvironment)

environment :: String -> Text -> IO Text
environment name fallback = T.pack . fromMaybe (T.unpack fallback) <$> lookupEnv name

-- The artifact ------------------------------------------------------------

-- | Everything the start writes, from its reads and the pure decision.
startArtifact :: StartFacts -> Decision -> StartArtifact
startArtifact facts decision = case decision of
  Start request -> started facts request
  No refusal -> refused facts (refusalReaction refusal) (refusalReason refusal)
  Marked _ -> refused facts Nothing "A mark was acknowledged."

-- | The artifact of a run that goes on: its entry on the state, the comment
-- with the new status line, the comment to post if a later job fails, and
-- the reaction.
started :: StartFacts -> StartRequest -> StartArtifact
started facts request =
  (baseArtifact facts run True (requestReason request))
    { startState = counted
    , startComment = comment
    , startOnFailure = onFailure
    , startReaction = reactionOn (requestCommentId request) (requestReaction request)
    , startGrantees = addLogins (requestLink request) (startFactsGrantees facts)
    }
  where
    options = startFactsOptions facts
    run = runInfo facts request
    counted = recordRun (entryOf facts request) (linkedState facts (requestLink request))
    posting = requestMode request == Review
    oldBody = maybe "" commentBody (startFactsBotComment facts)
    botCommentId = commentId <$> startFactsBotComment facts
    comment = commentWith counted (statusLine run)
    onFailure = commentWith (refundRun (optRunId options) counted) failureText
    -- the bot comment with this state and status line, for a run that posts
    commentWith state status
      | posting = Just CommentWrite{commentWriteId = botCommentId, commentWriteBody = cutToFit (withStatusAndState state status oldBody)}
      | otherwise = Nothing
    failureText =
      "Run "
        <> T.pack (show (optRunId options))
        <> " could not finish; `/verify` repeats it. Any earlier review is below."

-- | The artifact of a run that does not go on: no state entry, and the bot
-- comment, when there is one, shows the refusal in its status line. The
-- comment that asked for the run gets the refusal's reaction. A refusal
-- posts no new comment.
refused :: StartFacts -> Maybe Trigger.Reaction -> Text -> StartArtifact
refused facts reaction reason =
  (baseArtifact facts (dispatchRunInfo facts) False reason)
    { startComment = fmap showRefusal (startFactsBotComment facts)
    , startReaction = reactionOn (optComment (startFactsOptions facts)) reaction
    }
  where
    showRefusal comment = CommentWrite{commentWriteId = Just (commentId comment), commentWriteBody = cutToFit (withStatusLine reason (commentBody comment))}

-- | A decision's reaction on the comment that asked for the run, when there
-- are both.
reactionOn :: Maybe Int -> Maybe Trigger.Reaction -> Maybe Reaction
reactionOn asking reaction = do
  cid <- asking
  word <- reactionWord <$> reaction
  pure Reaction{reactionComment = cid, reactionContent = word}

-- | The fields every start artifact shares; the two outcomes add the rest.
baseArtifact :: StartFacts -> RunInfo -> Bool -> Text -> StartArtifact
baseArtifact facts run go reason =
  StartArtifact
    { startIssue = optIssue options
    , startRun = run
    , startGo = go
    , startReason = reason
    , startDeadline = minutesAfter (startFactsReviewMinutes facts) (startFactsAt facts)
    , startAsOf = optAsOf options
    , startBot = startFactsBot facts
    , startState = whoState (startFactsWho facts)
    , startComment = Nothing
    , startOnFailure = Nothing
    , startReaction = Nothing
    , startGrantees = startFactsGrantees facts
    , startChampions = startFactsChampions facts
    , startReviewers = startFactsReviewers facts
    , startTagging = startFactsTagging facts
    , startAreas = startFactsAreas facts
    }
  where
    options = startFactsOptions facts

-- | The run's entry on the state.
entryOf :: StartFacts -> StartRequest -> RunEntry
entryOf facts request =
  RunEntry
    { entryRun = optRunId (startFactsOptions facts)
    , entryAt = startFactsAt facts
    , entryBy = requestStarter request
    , entryVia = requestTrigger request
    , entryCharged = requestCharged request
    , entryRefunded = False
    }

-- | The run the start admits, with the decision's charge, force and
-- starter.
runInfo :: StartFacts -> StartRequest -> RunInfo
runInfo facts request =
  (dispatchRunInfo facts)
    { runTrigger = requestTrigger request
    , runMode = requestMode request
    , runStarter = requestStarter request
    , runTeamStaff = startedByStaff facts (requestStarter request)
    , runForce = requestForce request
    , runCharged = requestCharged request
    , runCommentId = requestCommentId request
    }

-- | The run as the dispatch names it, before a decision changes it.
dispatchRunInfo :: StartFacts -> RunInfo
dispatchRunInfo facts =
  RunInfo
    { runId = optRunId options
    , runAttempt = optRunAttempt options
    , runAt = startFactsAt facts
    , runTrigger = optTrigger options
    , runMode = optMode options
    , runStarter = optActor options
    , runTeamStaff = startedByStaff facts (optActor options)
    , runForce = False
    , runCharged = False
    , runCommentId = optComment options
    , runLocal = startFactsLocal facts
    }
  where
    options = startFactsOptions facts

-- | Whether the Fund's lists make a run's starter staff of either team. A
-- run that names nobody, such as the daily pass's, has no such starter.
-- 'Nothing' when the lists name no reviewer, as nothing then shows who is
-- staff.
startedByStaff :: StartFacts -> Maybe Text -> Maybe Bool
startedByStaff facts starter
  | null (startFactsReviewers facts) = Nothing
  | otherwise = Just (maybe False (whoTeamStaff (startFactsWho facts)) starter)

-- | The state with the report authors this run links added to its links.
linkedState :: StartFacts -> [Text] -> BotState
linkedState facts links = state{stateLinked = addLogins links (stateLinked state)}
  where
    state = whoState (startFactsWho facts)

-- | Logins added to a list, without case, each once.
addLogins :: [Text] -> [Text] -> [Text]
addLogins more base = base <> [login | login <- more, T.toLower login `notElem` map T.toLower base]

-- | @review@ or @measure@, as the workflow's output names it.
modeWord :: Mode -> Text
modeWord = \case
  Review -> "review"
  Measure -> "measure"

-- The reads the start makes with them ------------------------------------
