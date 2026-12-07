-- | The tools that decide: recording a claim, asking for a run, mapping an
-- item's evidence, and ending the pass. Each one runs what it decides
-- through the code's own checkers ('Dfreview.Verify.Claims.verifyClaim',
-- 'Dfreview.Evidence.Artifacts.judgeMapping') and answers with the refusal
-- when code does not accept it.
module Dfreview.Agent.Tools.Decide
  ( decisionTools
  , recordClaimTool
  , requestRunTool
  , setEvidenceTool
  , finishTool
  ) where

import Control.Monad (unless, when)
import Data.Aeson (object, (.=))
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Pass (Tool (..))
import Dfreview.Agent.State (AgentState (..), nextRunId, queueRun, setEvidence)
import Dfreview.Agent.Tools.Common (accepted, jsonField, textField, toolOf)
import Dfreview.Agent.Tools.Verdicts (confirmVerdictTool, reviseVerdictTool, setVerdictTool)
import Dfreview.Agent.Wire (failure, refusal)
import Dfreview.Evidence.Artifacts (judgeMapping)
import Dfreview.Sandbox.Templates (describeTemplates, localnetExports, scriptPath, templateCommand)
import Dfreview.Types.Claim (Standing (..), Trust (..), VerifiedClaim (..), claimType)
import Dfreview.Types.Evidence (MapStatus (..), Mapping (..))
import Dfreview.Types.Sandbox (QueuedRun (..), RunTemplate (..))
import Dfreview.Verify.Claims (verifyClaim)
import Dfreview.Verify.Sources (Facts (..), Sources (..))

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

-- | End the pass.
finishTool :: Tool AgentState
finishTool =
  toolOf
    "finish"
    "End this pass, once every item has what its prompt asks for."
    []
    True
    (\state _ -> pure (state{agentFinished = True}, accepted))
