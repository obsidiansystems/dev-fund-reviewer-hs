-- | The tools that decide: recording a claim, asking for a run, mapping an
-- item's evidence, setting, confirming and revising a verdict, and ending
-- the pass. Each one runs what it decides through the code's own checkers
-- ('Dfreview.Verify.Claims.verifyClaim', 'Dfreview.Evidence.Artifacts.judgeMapping',
-- 'Dfreview.Verify.Verdicts.checkVerdict') and answers with the refusal
-- when code does not accept it.
module Dfreview.Agent.Tools.Decide
  ( decisionTools
  , recordClaimTool
  , requestRunTool
  , setEvidenceTool
  , setVerdictTool
  , confirmVerdictTool
  , reviseVerdictTool
  , finishTool
  , runsRefusal
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), Value, eitherDecodeStrict', object, (.=))
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Agent.Loop (Tool (..))
import Dfreview.Agent.State (AgentState (..), confirmVerdict, nextRunId, queueRun, reviseVerdict, setEvidence, setVerdict)
import Dfreview.Agent.Tools.Read (textField, toolOf)
import Dfreview.Evidence.Artifacts (judgeMapping)
import Dfreview.Sandbox.Templates (describeTemplates, localnetExports, scriptPath, templateCommand)
import Dfreview.Types.Check (Check (..), findingId)
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), Standing (..), Trust (..), VerifiedClaim (..), claimType)
import Dfreview.Types.Evidence (MapStatus (..), Mapping (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), Spec (..))
import Dfreview.Types.Sandbox (QueuedRun (..), RunTemplate (..))
import Dfreview.Types.Verdict (ItemVerdict (..))
import Dfreview.Verify.Claims (verifyClaim)
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Dfreview.Verify.Verdicts (checkVerdict)

-- | The decision tools of every pass; each pass takes the ones its prompt names.
decisionTools :: [Tool AgentState]
decisionTools =
  [ recordClaimTool
  , requestRunTool
  , setEvidenceTool
  , setVerdictTool
  , confirmVerdictTool
  , reviseVerdictTool
  , finishTool
  ]

-- | A field of a tool's input that holds JSON, read as a domain value, or
-- why it is not one.
jsonField :: FromJSON a => Value -> Text -> Either Text a
jsonField input key = either (Left . T.pack) Right (eitherDecodeStrict' (TE.encodeUtf8 (textField input key)))

-- | Code does not accept the call, with the sentence that says why.
refusal :: Text -> Value
refusal why = object ["refused" .= why]

-- | An answer that failed, which the model reads as an error.
failure :: Text -> Value
failure why = object ["error" .= why]

-- | The answer to a call code accepted.
accepted :: Value
accepted = object ["ok" .= True]

-- The claim ----------------------------------------------------------

-- | Record a fact the model will rely on; code opens the source and accepts or refuses it.
recordClaimTool :: Tool AgentState
recordClaimTool =
  toolOf
    "record_claim"
    "Record a fact you will rely on. Give its location as the JSON of a claim in the field claim; code opens the source and returns what it read, or why it refused."
    ["claim"]
    False
    ( \state input -> case jsonField input "claim" of
        Left why -> pure (state, failure ("not a claim: " <> why))
        Right claim -> do
          outcome <- verifyClaim (agentSources state) (agentFacts state) claim
          pure $ case outcome of
            Left why -> (state, refusal why)
            Right verified ->
              ( state{agentClaims = Map.insert (claimId verified) verified (agentClaims state)}
              , object
                  [ "claim" .= claimId verified
                  , "type" .= claimType (claimInput verified)
                  , "trust" .= trustWord (claimTrust verified)
                  , "standing" .= standingWord (claimStanding verified)
                  , "summary" .= claimSummary verified
                  ]
              )
    )

trustWord :: Trust -> Text
trustWord = \case
  Independent -> "independent"
  Harness -> "harness"
  Grantee -> "grantee"
  Web -> "web"

standingWord :: Standing -> Text
standingWord = \case
  Observed -> "observed"
  Failed -> "failed"
  Stated -> "stated"
  Unverifiable -> "unverifiable"

-- The run ------------------------------------------------------------

-- | The most runs one review may ask for.
runLimit :: Int
runLimit = 4

-- | The template a tool input names, read without case, or 'Nothing'.
templateOf :: Text -> Maybe RunTemplate
templateOf name = find ((== T.toLower name) . templateWord) [minBound .. maxBound]
  where
    templateWord = \case
      NodeScript -> "node_script"
      CargoTest -> "cargo_test"
      CargoBuild -> "cargo_build"
      CargoRun -> "cargo_run"
      GoTest -> "go_test"
      Pytest -> "pytest"
      DamlTest -> "daml_test"
      DamlBuild -> "daml_build"
      MavenTest -> "maven_test"
      GradleTest -> "gradle_test"
      SbtTask -> "sbt_task"
      MakeTarget -> "make_target"
      RepoScript -> "repo_script"

-- | Why a run cannot be what the repository holds, when the files read
-- for this review show that: a script that is not in the repository.
-- The test host checks the build files itself when it plans the run.
absentScript :: AgentState -> Text -> RunTemplate -> [Text] -> Maybe Text
absentScript state repo template args = case (template, args) of
  (RepoScript, path : _) -> case (scriptPath path, sourceFiles (agentSources state) repo) of
    (Just clean, Just paths)
      | T.unpack clean `elem` paths -> Nothing
      | otherwise -> Just (clean <> " is not a file of " <> repo <> " at the delivered commit")
    (_, Nothing) -> Just (repo <> " is not a delivered repository that this review read")
    (Nothing, _) -> Just "give the path of a shell script in the repository"
  _ -> Nothing

-- | Ask the test environment to build, test or run the delivered code.
requestRunTool :: Tool AgentState
requestRunTool =
  toolOf
    "request_run"
    ( "Build, test or run the delivered code in the test environment. The run is queued: the next pass reads its log with read_run_log and cites it with RUN_RESULT. The templates:\n"
        <> describeTemplates
    )
    ["repo", "template", "args", "localnet", "env"]
    False
    (\state input -> pure (either ((,) state . failure) id (queue state input)))
  where
    queue state input = do
      let name = textField input "template"
          args = T.words (textField input "args")
          repo = textField input "repo"
          localnet = textField input "localnet" == "true"
          runs = agentQueued state
      template <- maybe (Left ("unknown template " <> name)) Right (templateOf name)
      _ <- templateCommand template args
      maybe (Right ()) Left (absentScript state repo template args)
      variables <- mapM pairOf (T.words (textField input "env"))
      _ <- localnetExports variables
      unless (localnet || null variables) $ Left "only a run on LocalNet sets variables: give localnet true"
      unless (agentRunsOpen state) $ Left "no runs are taken any more in this review"
      when (length runs >= runLimit) $ Left ("at most " <> T.pack (show runLimit) <> " runs per review")
      let run =
            QueuedRun
              { queuedId = nextRunId runs
              , queuedRepo = repo
              , queuedTemplate = template
              , queuedArgs = args
              , queuedLocalnet = localnet
              , queuedEnv = variables
              }
      Right
        ( queueRun run state
        , object
            [ "run_id" .= queuedId run
            , "note" .= ("The run is queued: the next pass reads its log with read_run_log and cites it with RUN_RESULT; this pass cannot." :: Text)
            ]
        )
    -- One NAME=VARIABLE pair of the env field.
    pairOf word = case T.breakOn "=" word of
      (name, rest) | not (T.null name), Just source <- T.stripPrefix "=" rest -> Right (name, source)
      _ -> Left (word <> " is not a NAME=VARIABLE pair")

-- The evidence map ---------------------------------------------------

-- | The map status a tool input names.
mapStatusOf :: Text -> Maybe MapStatus
mapStatusOf name = find ((== T.toLower name) . statusWord) [minBound .. maxBound]
  where
    statusWord = \case
      MapEvidence -> "evidence"
      MapStatement -> "statement"
      MapNotDelivered -> "not_delivered"
      MapPrivate -> "private"
      MapNone -> "none"

-- | Say where the delivery report gives the evidence for one item.
setEvidenceTool :: Tool AgentState
setEvidenceTool =
  toolOf
    "set_evidence"
    "Say where the delivery report gives the evidence for one item. status: evidence | statement | not_delivered | private | none."
    ["item", "status", "claims"]
    True
    ( \state input ->
        let item = textField input "item"
            claims = T.words (textField input "claims")
            facts = agentFacts state
         in pure $ case mapStatusOf (textField input "status") of
              Nothing -> (state, failure "unknown status")
              Just status
                | status == MapNone && not (null claims) -> (state, refusal "none cites no claims")
                | otherwise ->
                    let mapping = Mapping{mappingItem = item, mappingStatus = status, mappingClaims = claims}
                     in case judgeMapping (factsContext facts) (factsChecks facts) (agentClaims state) mapping of
                          Left why -> (state, refusal why)
                          Right () -> (setEvidence item mapping state, accepted)
    )

-- The verdicts -------------------------------------------------------

-- | Why the runs pass does not record this verdict change, or 'Nothing'.
-- That pass may set again only a verdict that rests on a run.
runsRefusal :: [Check] -> Map Text VerifiedClaim -> Map Text ItemVerdict -> ItemVerdict -> Maybe Text
runsRefusal checks claims standing now
  | not (Map.member (verdictItem now) standing) = Nothing
  | any ofRun (mapMaybe (`Map.lookup` claims) (verdictClaims now)) = Nothing
  | otherwise =
      Just
        ( "this pass sets again only a verdict that the runs change, and "
            <> verdictItem now
            <> " stands as the earlier pass left it: cite the RUN_RESULT, RUN_LINES or MS-RUN code check the change rests on, or leave it as it is"
        )
  where
    ofRun claim = case claimInput claim of
      RunResult{} -> True
      RunLines{} -> True
      CodeCheck finding -> any (\check -> findingId check == finding && checkRule check == "MS-RUN") checks
      NotVerifiable reason _ -> reason == RunNotAvailable
      _ -> False

-- | Set the verdict or heads-up for one item.
setVerdictTool :: Tool AgentState
setVerdictTool =
  toolOf
    "set_verdict"
    "Set the verdict or heads-up for one item. Give the ItemVerdict as JSON in the field verdict."
    ["verdict"]
    True
    ( \state input -> pure $ case jsonField input "verdict" of
        Left why -> (state, failure ("not a verdict: " <> why))
        Right verdict ->
          case runsRefusal (factsChecks (agentFacts state)) (agentClaims state) (agentVerdicts state) verdict of
            Just why -> (state, refusal why)
            Nothing -> case checkVerdict (criteriaOf state) (agentClaims state) verdict of
              Left why -> (state, refusal why)
              Right () -> (setVerdict verdict state, accepted)
    )

criteriaOf :: AgentState -> [Criterion]
criteriaOf state = specCriteria (contextSpec (factsContext (agentFacts state)))

-- | Confirm a verdict after trying to break it.
confirmVerdictTool :: Tool AgentState
confirmVerdictTool =
  toolOf
    "confirm_verdict"
    "Keep a verdict or heads-up after trying to break it. Give the item id in the field item."
    ["item"]
    True
    ( \state input ->
        let item = textField input "item"
         in pure $
              if Map.member item (agentVerdicts state)
                then (confirmVerdict item state, accepted)
                else (state, failure ("no verdict for " <> item))
    )

-- | Replace a verdict or heads-up the model broke, with what broke the old one.
reviseVerdictTool :: Tool AgentState
reviseVerdictTool =
  toolOf
    "revise_verdict"
    "Replace a verdict or heads-up you broke. Give the new ItemVerdict as JSON in the field verdict, and one sentence on what broke the old one in the field why."
    ["verdict", "why"]
    True
    ( \state input -> pure $ case jsonField input "verdict" of
        Left why -> (state, failure ("not a verdict: " <> why))
        Right verdict
          | not (Map.member (verdictItem verdict) (agentVerdicts state)) ->
              (state, failure ("no verdict for " <> verdictItem verdict <> " to revise; set_verdict sets a new one"))
          | otherwise -> case checkVerdict (criteriaOf state) (agentClaims state) verdict of
              Left refused -> (state, refusal refused)
              Right () -> (reviseVerdict (verdictItem verdict) (textField input "why") verdict state, accepted)
    )

-- | End the pass.
finishTool :: Tool AgentState
finishTool =
  toolOf
    "finish"
    "End this pass, once every item has what its prompt asks for."
    []
    True
    (\state _ -> pure (state{agentFinished = True}, accepted))
