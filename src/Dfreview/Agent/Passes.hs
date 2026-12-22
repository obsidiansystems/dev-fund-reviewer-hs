-- | The three passes of the assessment: the first pass gives every item a
-- verdict or heads-up, the runs pass reads the test environment's results
-- and revises only what a run changes, and the refute pass tries to break
-- each verdict. 'finishAssessment' is pure: it makes Can't verify of every
-- verdict the refute pass never checked or never reached, and keeps only
-- the claims a verdict cites.
module Dfreview.Agent.Passes
  ( investigatePass
  , runsPass
  , runsFirst
  , refutePass
  , issueLine
  , sourceOf
  , investigateTools
  , runsTools
  , finishAssessment
  , notRefuted
  , notReached
  , recordLine
  ) where

import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Instructions (instructionsOf, knowledgeOf)
import Dfreview.Agent.Loop (runPass)
import Dfreview.Agent.Model (Model)
import Dfreview.Agent.Pass (Budget, Pass (..), PassResult (..), Tool)
import Dfreview.Agent.Pass qualified as Pass
import Dfreview.Agent.State (AgentState (..))
import Dfreview.Agent.Tools.Common (dataBlock)
import Dfreview.Agent.Tools.Decide (finishTool, recordClaimTool, requestRunTool)
import Dfreview.Agent.Tools.Read (readTools)
import Dfreview.Agent.Tools.Verdicts (confirmVerdictTool, reviseVerdictTool, setVerdictTool)
import Dfreview.Config (Root)
import Dfreview.Config.Limits (PassCaps)
import Dfreview.Sandbox.Templates (templateCommand)
import Dfreview.Types.Check (Check (..), Status (..), findingId)
import Dfreview.Types.Claim (VerifiedClaim (..), claimInput, claimType)
import Dfreview.Types.Milestone (Context (..), Criterion (..), IssueRef (..), Spec (..), SpecSource (..))
import Dfreview.Types.Sandbox (QueuedRun (..), RunRecord (..), networkWords)
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import Dfreview.Verify.Claims.Common (runStarted)
import Dfreview.Verify.Sources (Facts (..))

-- | The name of the not-refuted reason: a verdict the refute pass did not check.
notRefuted :: Text
notRefuted = "The second pass did not check this verdict."

-- | The name of the not-reached reason: a criterion no pass gave a verdict.
notReached :: Text
notReached = "The review did not reach this criterion."

-- | The tools of the first pass: the reads, the claims, request_run, set_verdict and finish.
investigateTools :: [Tool AgentState]
investigateTools = readTools <> [recordClaimTool, requestRunTool, setVerdictTool False, finishTool]

-- | The tools of the runs pass: the same, but set_verdict sets again only what a run changes.
runsTools :: [Tool AgentState]
runsTools = readTools <> [recordClaimTool, requestRunTool, setVerdictTool True, finishTool]

-- | The tools of the refute pass: the reads, the claims, confirm, revise and finish.
refuteTools :: [Tool AgentState]
refuteTools = readTools <> [recordClaimTool, confirmVerdictTool, reviseVerdictTool, finishTool]

-- | What the three passes share: the instructions of the pass with the
-- knowledge pack, the limits, and the file its conversation is written to.
assessmentPass :: Root -> Text -> PassCaps -> FilePath -> [Tool AgentState] -> Text -> IO (Pass AgentState)
assessmentPass root name caps transcript tools first = do
  system <- instructionsOf root (T.unpack name)
  knowledge <- knowledgeOf root
  pure
    Pass.Pass
      { passName = name
      , passSystem = system : knowledge
      , passFirstMessage = first
      , passEffort = "high"
      , passTools = tools
      , passCaps = caps
      , passFinished = agentFinished
      , passReopen = \state -> state{agentFinished = False}
      , passLimitNote = "Tool call limit reached. Set the remaining verdicts from what you have, then call finish."
      , passTranscript = Just transcript
      }

-- | The first pass: every item a verdict or heads-up.
investigatePass :: Root -> Model -> Budget -> PassCaps -> FilePath -> AgentState -> IO (PassResult AgentState)
investigatePass root model budget caps transcript state = do
  pass <- assessmentPass root "investigate" caps transcript investigateTools (investigateFirst (agentFacts state))
  runPass model budget pass state

-- | The pass that reads the runs; 'Nothing' when no run was asked for and none has a record.
runsPass
  :: Root
  -> Model
  -> Budget
  -> PassCaps
  -> FilePath
  -> [Check]
  -> [QueuedRun]
  -> [RunRecord]
  -> AgentState
  -> IO (Maybe (PassResult AgentState))
runsPass root model budget caps transcript checks queued runs state =
  case runsFirst (agentFacts state) checks queued runs (agentVerdicts state) of
    Nothing -> pure Nothing
    Just first -> do
      pass <- assessmentPass root "runs" caps transcript runsTools first
      Just <$> runPass model budget pass state

-- | The pass that tries to break each verdict; 'Nothing' when none stand.
refutePass :: Root -> Model -> Budget -> PassCaps -> FilePath -> AgentState -> IO (Maybe (PassResult AgentState))
refutePass root model budget caps transcript state
  | Map.null (agentVerdicts state) = pure Nothing
  | otherwise = do
      pass <- assessmentPass root "refute" caps transcript refuteTools (refuteFirst (agentFacts state) (agentClaims state) (agentVerdicts state))
      -- this pass sets no verdict of its own: it confirms or revises the ones it tried to break
      Just <$> runPass model budget pass{passLimitNote = "Tool call limit reached. Confirm or revise the verdicts you tried to break, then call finish."} state

-- The first messages -------------------------------------------------

-- | The first pass's message: the items to judge and where the criteria come from.
investigateFirst :: Dfreview.Verify.Sources.Facts -> Text
investigateFirst facts =
  T.unlines
    [ issueLine issue
    , "Items to judge: " <> T.intercalate ", " (map criterionId items) <> "."
    , "The criteria come from " <> sourceOf (contextSpec context) <> "."
    , "Start with read_milestone and get_code_checks."
    ]
  where
    context = factsContext facts
    issue = contextIssue context
    items = specCriteria (contextSpec context)

-- | The first line of a pass's first message: the milestone issue's number and title.
issueLine :: IssueRef -> Text
issueLine issue = "Milestone issue #" <> T.pack (show (issueRefNumber issue)) <> ": " <> issueRefTitle issue <> "."

-- | Where the criteria come from, as a pass's first message names it.
sourceOf :: Spec -> Text
sourceOf spec = case specSource spec of
  FromProposal -> "the approved proposal"
  FromIssue why -> "the issue body, because " <> why

-- | The runs pass's message: what ran, what did not start, what was asked
-- for and came back with no record, and the verdicts as they stand.
-- 'Nothing' when no run was asked for and none has a record. Every review
-- has code checks, the delivery check at least, so they alone are no sign
-- that anything ran; a run asked for with no record still needs the pass,
-- which can say that the run is not available.
runsFirst
  :: Dfreview.Verify.Sources.Facts
  -> [Check]
  -> [QueuedRun]
  -> [RunRecord]
  -> Map Text ItemVerdict
  -> Maybe Text
runsFirst _ _ [] [] _ = Nothing
runsFirst facts checks queued runs standing =
  Just . T.unlines $
    ( [issueLine issue]
        <> ["The test environment has run " <> (if null unstarted && null unrecorded then "" else "some of ") <> "this review's builds and tests." | not (null started)]
        <> ["The code checks (get_code_checks; cite them as CODE_CHECK):"]
        <> [ "  " <> findingId check <> " " <> checkSubject check <> ": " <> statusWord (checkStatus check)
           | check <- checks
           ]
        <> section "The runs, this review's own and the ones you asked for (read_run_log; cite them as RUN_RESULT or RUN_LINES):" (map recordLine started)
        <> section ("The runs that did not start" <> noResult) (map recordLine unstarted)
        <> section ("The runs you asked for that came back with no record" <> noResult) (map queuedLine unrecorded)
        <> ["The verdicts the earlier pass gave, which stand unless a run changes them:"]
        <> ["  " <> standingLine v | v <- Map.elems standing]
    )
  where
    context = factsContext facts
    issue = contextIssue context
    (started, unstarted) = partition runStarted runs
    unrecorded = [run | run <- queued, queuedId run `notElem` map recordId runs]
    -- how the heading of runs with nothing to cite ends
    noResult = ", so with no result or log (for an item that rests on one, cite a NOT_VERIFIABLE claim RUN_NOT_AVAILABLE):"

-- | A heading with its rows indented under it, or nothing when there are no rows.
section :: Text -> [Text] -> [Text]
section _ [] = []
section heading rows = heading : map ("  " <>) rows

statusWord :: Status -> Text
statusWord = \case
  Dfreview.Types.Check.Pass -> "pass"
  Dfreview.Types.Check.Fail -> "fail"
  Dfreview.Types.Check.Unverified -> "unverified"

-- | A verdict as the model writes it in set_verdict and revise_verdict.
verdictWord :: Verdict -> Text
verdictWord = \case
  Met -> "met"
  Partly -> "partly"
  NotMet -> "not_met"
  CannotVerify -> "cannot_verify"
  HeadsUp -> "heads_up"

-- | One run as the runs pass's message lists it: how it ended, or why it
-- never started.
recordLine :: RunRecord -> Text
recordLine run =
  recordId run
    <> ":"
    <> (if T.null (recordCommand run) then "" else " " <> recordCommand run)
    <> " on "
    <> recordRepo run
    <> ended
  where
    ended = case recordLog run of
      -- the host's own words, which can quote names the team chose
      Nothing -> ", not run: " <> dataBlock "test-host" (fromMaybe (recordDetail run) (T.stripPrefix "not run: " (recordDetail run)))
      Just _ ->
        ", exit "
          <> maybe "unknown" (T.pack . show) (recordExit run)
          <> (if recordTimedOut run then ", timed out" else "")
          <> ", "
          <> networkWords (recordNetwork run)

-- | A run the earlier pass asked for: its id, its command, or why its
-- template refuses its arguments, and the repository.
queuedLine :: QueuedRun -> Text
queuedLine run = queuedId run <> ": " <> either id id (templateCommand (queuedTemplate run) (queuedArgs run)) <> " on " <> queuedRepo run

-- | A verdict in one line: its item, the verdict and its reason.
standingLine :: ItemVerdict -> Text
standingLine verdict =
  verdictItem verdict <> ": " <> verdictWord (verdictVerdict verdict) <> " — " <> verdictReason verdict

-- | The refute pass's message: each verdict with its claims.
refuteFirst
  :: Dfreview.Verify.Sources.Facts
  -> Map Text VerifiedClaim
  -> Map Text ItemVerdict
  -> Text
refuteFirst facts claims verdicts =
  T.unlines
    ( [ issueLine issue
      , "The verdicts to check, with the claims they cite. Confirm the ones that stand with confirm_verdict, and revise the rest with revise_verdict. Then call finish."
      ]
        <> [verdictLine claims v | v <- Map.elems verdicts]
    )
  where
    issue = contextIssue (factsContext facts)

verdictLine :: Map Text VerifiedClaim -> ItemVerdict -> Text
verdictLine claims verdict =
  T.unlines
    [ standingLine verdict
    , "  claims: " <> T.intercalate ", " (map claimLine (verdictClaims verdict))
    ]
  where
    claimLine ident = case Map.lookup ident claims of
      Nothing -> ident
      Just claim -> ident <> " (" <> claimType (claimInput claim) <> ")"

-- The pure end of the passes ----------------------------------------

-- | The assessment from what the passes left: a verdict the refute pass
-- neither confirmed nor revised, and a criterion no pass reached, become
-- Can't verify; only the claims the verdicts cite are kept.
finishAssessment
  :: [Criterion]
  -> Map Text VerifiedClaim
  -> Map Text ItemVerdict
  -> Text
  -- ^ The model that served the passes.
  -> Maybe Text
  -- ^ Why a pass stopped early, when one did.
  -> Assessment
finishAssessment criteria claims verdicts model stopped =
  Assessment
    { assessmentVerdicts = map demote items
    , assessmentClaims = [claim | claim <- Map.elems claims, claimId claim `elem` cited]
    , assessmentModel = model
    , assessmentStopped = stopped
    }
  where
    items = map criterionId criteria
    demote item = case Map.lookup item verdicts of
      Nothing -> unreached item
      Just verdict
        | isNothing (verdictRefutation verdict) -> unrefuted verdict
        | otherwise -> verdict
    unrefuted verdict =
      verdict
        { verdictVerdict = CannotVerify
        , verdictReason = notRefuted
        , verdictChecked = Nothing
        }
    unreached item =
      ItemVerdict
        { verdictItem = item
        , verdictVerdict = CannotVerify
        , verdictReason = notReached
        , verdictChecked = Nothing
        , verdictClaims = []
        , verdictRefutation = Nothing
        }
    cited = concatMap (verdictClaims . demote) items
