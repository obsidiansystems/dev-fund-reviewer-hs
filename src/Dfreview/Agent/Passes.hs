-- | The three passes of the assessment: the first pass gives every item a
-- verdict or heads-up, the runs pass reads the test environment's results
-- and revises only what a run changes, and the refute pass tries to break
-- each verdict. 'finishAssessment' is pure: it makes Can't verify of every
-- verdict the refute pass never checked or never reached, and keeps only
-- the claims a verdict cites.
module Dfreview.Agent.Passes
  ( investigatePass
  , investigateFirst
  , runsPass
  , runsFirst
  , refutePass
  , refuteFirst
  , sourceOf
  , investigateTools
  , runsTools
  , finishAssessment
  , notRefuted
  , notReached
  , recordLine
  , runRows
  ) where

import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Instructions (instructionsOf, knowledgeOf)
import Dfreview.Agent.Loop (runPass)
import Dfreview.Agent.Model (Model)
import Dfreview.Agent.Pass (Budget, Pass (..), PassResult (..), Tool)
import Dfreview.Agent.Pass qualified as Pass
import Dfreview.Agent.RunSettings (deliveredSettings)
import Dfreview.Agent.State (AgentState (..), addQuotedPages)
import Dfreview.Agent.Tools.Common (block, checksOrigin, issueHeader, readingOrigin)
import Dfreview.Agent.Tools.Decide (finishClaimsTool, finishTool, recordClaimTool, requestRunTool)
import Dfreview.Agent.Tools.Read (readTools)
import Dfreview.Agent.Tools.Verdicts (confirmVerdictTool, criteriaOf, reviseVerdictTool, setVerdictTool)
import Dfreview.Config (Root)
import Dfreview.Config.Limits (PassCaps)
import Dfreview.Evidence.Artifacts (deadEvidence)
import Dfreview.Json (enumWord)
import Dfreview.Sandbox.Templates (templateCommand)
import Dfreview.Text (cut, sentenceList)
import Dfreview.Types.Check (Check (..), findingId)
import Dfreview.Types.Check qualified as Check
import Dfreview.Types.Claim (VerifiedClaim (..), claimInput, claimType)
import Dfreview.Types.Evidence (EvidenceMap (..), MapStatus (..), Mapping (..), claimsNamed)
import Dfreview.Types.Milestone (Context (..), Criterion (..), Spec (..), SpecSource (..), contextRepos)
import Dfreview.Types.Sandbox (QueuedRun (..), RunRecord (..), networkWords, runText)
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..), notReached, notRefuted)
import Dfreview.Verify.Claims.Common (hasLog)
import Dfreview.Verify.Sources (Facts (..))

-- | The tools of the first pass: the reads, the claims, request_run, set_verdict and finish.
investigateTools :: [Tool AgentState]
investigateTools = readTools <> [recordClaimTool, requestRunTool, setVerdictTool False, finishClaimsTool]

-- | The tools of the runs pass: the same, but set_verdict sets again only
-- what a run changes, and finish ends the pass at once.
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
      , passAtLimit = \state -> state{agentFinishEnds = True}
      , passLimitNote = "Tool call limit reached. Set the remaining verdicts from what you have, then call finish."
      , passTranscript = Just transcript
      }

-- | The first pass: every item a verdict or heads-up; 'Nothing' when there
-- is no item to judge.
investigatePass
  :: Root
  -> Model
  -> Budget
  -> PassCaps
  -> FilePath
  -> Maybe EvidenceMap
  -> AgentState
  -> IO (Maybe (PassResult AgentState))
investigatePass root model budget caps transcript found state
  | null (criteriaOf state) = pure Nothing
  | otherwise = do
      settings <- deliveredSettings (agentSources state) (contextRepos (factsContext facts))
      pass <- assessmentPass root "investigate" caps transcript investigateTools (investigateFirst found settings facts)
      Just <$> runPass model budget pass (addQuotedPages (foldMap evidenceMapClaims found) state)
  where
    facts = agentFacts state

-- | The pass that reads the runs; 'Nothing' when no run was asked for and
-- none has a record, or there is no item to judge.
runsPass
  :: Root
  -> Model
  -> Budget
  -> PassCaps
  -> FilePath
  -> [QueuedRun]
  -> AgentState
  -> IO (Maybe (PassResult AgentState))
runsPass root model budget caps transcript queued state =
  case runsFirst queued state of
    Nothing -> pure Nothing
    Just first -> do
      pass <- assessmentPass root "runs" caps transcript runsTools first
      Just <$> runPass model budget pass state

-- | The pass that tries to break each verdict; 'Nothing' when none stand.
refutePass
  :: Root
  -> Model
  -> Budget
  -> PassCaps
  -> FilePath
  -> [QueuedRun]
  -> AgentState
  -> IO (Maybe (PassResult AgentState))
refutePass root model budget caps transcript queued state
  | Map.null (agentVerdicts state) = pure Nothing
  | otherwise = do
      pass <- assessmentPass root "refute" caps transcript refuteTools (refuteFirst queued state)
      -- this pass sets no verdict of its own: it confirms or revises the ones it tried to break
      Just <$> runPass model budget pass{passLimitNote = "Tool call limit reached. Confirm or revise the verdicts you tried to break, then call finish."} state

-- The first messages -------------------------------------------------

-- | The investigation's message: the items to judge, where they come from,
-- what the evidence check found for each, and what 'deliveredSettings' says.
investigateFirst :: Maybe EvidenceMap -> Maybe Text -> Facts -> Text
investigateFirst found settings facts =
  T.unlines
    ( [ issueHeader context
      , "Items to judge: " <> T.intercalate ", " (map criterionId items) <> "."
      , sourceOf spec
      ]
        <> maybe [] (foundLines facts) found
        <> maybeToList settings
        <> ["Start with read_milestone and get_code_checks."]
    )
  where
    context = factsContext facts
    spec = contextSpec context
    items = specCriteria spec

-- | Where the evidence check found something for each item, so that the
-- investigation opens what stands there. The lines of the report and the
-- pages are named and not quoted, since the pass reads them itself. An item
-- that the report only states, says was not delivered or calls private is left
-- out, since its lines hold nothing to open, and so is one whose only evidence
-- does not exist ('deadEvidence').
foundLines :: Facts -> EvidenceMap -> [Text]
foundLines Facts{factsContext = context, factsChecks = checks} found =
  [ "Where the evidence check found something for an item. That is no proof by itself. \
    \Open what stands there, the tests above all, before you judge the item:\n"
      <> block readingOrigin (T.intercalate "\n" rows)
  | not (null rows)
  ]
  where
    rows =
      [ item <> ": " <> T.intercalate "; " (map claimSummary claims)
      | Mapping{mappingItem = item, mappingStatus = MapEvidence, mappingClaims = ids} <- evidenceMapMappings found
      , claims@(_ : _) <- [claimsNamed found ids]
      , null (deadEvidence context checks claims)
      ]

-- | The sentence of a pass's first message that says where the criteria come
-- from.
sourceOf :: Spec -> Text
sourceOf spec = "The criteria come from " <> source <> "."
  where
    source = case specSource spec of
      FromProposal -> "the approved proposal"
      FromIssue why -> "the issue body, because " <> why

-- | The runs pass's message: what ran, what has no log, what was asked
-- for and came back with no record, and the verdicts as they stand.
-- 'Nothing' when no run was asked for and none has a record, or there is no
-- item to judge. Every review has code checks, the delivery check at least,
-- so they alone are no sign that anything ran; a run asked for with no
-- record still needs the pass, which can say that the run is not available.
runsFirst :: [QueuedRun] -> AgentState -> Maybe Text
runsFirst queued state
  | null (criteriaOf state) || (null queued && null runs) = Nothing
  | otherwise = Just (T.unlines rows)
  where
    rows =
      [issueHeader (factsContext facts)]
        <> ["The test environment has run " <> (if null unstarted && null unrecorded then "" else "some of ") <> "this review's builds and tests." | not (null started)]
        <> ["The code checks (get_code_checks; cite them as CODE_CHECK):"]
        <> [block checksOrigin (T.intercalate "\n" (map checkRow (factsChecks facts)))]
        <> section "The runs, this review's own and the ones you asked for (read_run_log; cite them as RUN_RESULT or RUN_LINES):" (runRows queued started)
        <> section ("The runs that did not start or left no log" <> noResult) (map recordLine unstarted)
        <> section ("The runs you asked for that came back with no record" <> noResult) (map queuedLine unrecorded)
        <> ["The verdicts the earlier pass gave, which stand unless a run changes them:"]
        <> verdictLines state
    facts = agentFacts state
    runs = factsRuns facts
    (started, unstarted) = partition hasLog runs
    unrecorded = [run | run <- queued, queuedId run `notElem` map recordId runs]
    checkRow check = findingId check <> " " <> checkSubject check <> ": " <> enumWord (checkStatus check)
    -- how the heading of runs with nothing to cite ends
    noResult = ", so with no result (for an item that rests on one, cite a NOT_VERIFIABLE claim RUN_NOT_AVAILABLE):"

-- | A heading with its rows indented under it, or nothing when there are no rows.
section :: Text -> [Text] -> [Text]
section _ [] = []
section heading rows = heading : map ("  " <>) rows

-- | One run as the runs pass's message lists it: how it ended ('runText'),
-- or why it has no result. A run that did not pass says why, as the test
-- host judged it: a build before the tests can fail a run whose own command
-- exited 0.
recordLine :: RunRecord -> Text
recordLine run =
  recordId run
    <> ":"
    <> (if T.null (recordCommand run) then "" else " " <> recordCommand run)
    <> " on "
    <> recordRepo run
    <> ended
  where
    why = recordDetail run
    ended = case recordLog run of
      -- the host's own words, which can quote names the team chose
      Nothing -> ", not run: " <> block "test-host" (fromMaybe why (T.stripPrefix "not run: " why))
      Just _ -> ", " <> runText run <> ", " <> networkWords (recordNetwork run) <> judged
    judged = case recordStatus run of
      Check.Pass -> ""
      status -> ", " <> enumWord status <> ": " <> block "test-host" why

-- | The lines of these runs, each as 'recordLine' gives it. Under a run on
-- LocalNet that started stand the variables that the first pass asked to set
-- for it, since a test that skips its work can name one of them as missing.
runRows :: [QueuedRun] -> [RunRecord] -> [Text]
runRows queued = concatMap rows
  where
    rows run = recordLine run : ["  it was given " <> sentenceList given | hasLog run, let given = variablesOf run, not (null given)]
    variablesOf run = [name <> " from " <> source | asked <- queued, queuedId asked == recordId run, (name, source) <- queuedEnv asked]

-- | A run the earlier pass asked for: its id, its command, or why its
-- template refuses its arguments, and the repository.
queuedLine :: QueuedRun -> Text
queuedLine run = queuedId run <> ": " <> either id id (templateCommand (queuedTemplate run) (queuedArgs run)) <> " on " <> queuedRepo run

-- | The refute pass's message: the runs, each as the runs pass's message
-- lists it, and the verdicts as they stand.
refuteFirst :: [QueuedRun] -> AgentState -> Text
refuteFirst queued state =
  T.unlines
    ( [issueHeader (factsContext facts)]
        <> section "The runs, this review's own and the ones the first pass asked for (read_run_log):" (runRows queued (factsRuns facts))
        <> ["The verdicts to check, with the claims they cite. Try to break each one. Call confirm_verdict when it stands and revise_verdict when it does not. Then call finish."]
        <> verdictLines state
    )
  where
    facts = agentFacts state

-- | The verdicts as the first messages of the runs pass and the refute pass
-- show them, in the order of the milestone's items. Each is given as the
-- model writes it in set_verdict and revise_verdict, with its reason, and
-- under it what a heads-up looked at, the item's own words and its claims.
verdictLines :: AgentState -> [Text]
verdictLines state =
  concat [shown item verdict | item <- criteriaOf state, Just verdict <- [Map.lookup (criterionId item) (agentVerdicts state)]]
  where
    shown item verdict =
      section
        (verdictItem verdict <> ": " <> enumWord (verdictVerdict verdict) <> " — " <> verdictReason verdict)
        ( ["checked: " <> checked | Just checked <- [verdictChecked verdict]]
            <> ["the item's own words: " <> block "team" (criterionText item)]
            <> map claimLine (mapMaybe (`Map.lookup` agentClaims state) (verdictClaims verdict))
        )

-- | A claim as a verdict's lines list it: its id, its type, its standing,
-- and in a data block its summary and the start of its quote.
claimLine :: VerifiedClaim -> Text
claimLine claim =
  claimId claim <> " (" <> claimType (claimInput claim) <> ", " <> enumWord (claimStanding claim) <> "): " <> block readingOrigin reading
  where
    reading = claimSummary claim <> maybe "" ((":\n" <>) . cut 300) (claimQuote claim)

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
