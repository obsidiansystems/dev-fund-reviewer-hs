-- | The tools that decide: recording a claim, asking for a run, mapping an
-- item's evidence, and ending the pass. Each one runs what it decides
-- through the code's own checkers ('Dfreview.Verify.Claims.verifyClaim',
-- 'Dfreview.Evidence.Artifacts.judgeMapping') and answers with the refusal
-- when code does not accept it.
module Dfreview.Agent.Tools.Decide
  ( recordClaimTool
  , claimForms
  , modelSummary
  , requestRunTool
  , setEvidenceTool
  , finishMapTool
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
import Dfreview.Agent.Tools.Common (accepted, dataBlock, jsonField, textField, toolOf)
import Dfreview.Agent.Tools.Read (pageRefusal)
import Dfreview.Agent.Tools.Verdicts (criteriaOf)
import Dfreview.Agent.Wire (failure, refusal)
import Dfreview.Evidence.Artifacts (judgeMapping)
import Dfreview.Sandbox.Templates (describeTemplates, localnetExports, scriptPath, templateCommand)
import Dfreview.Spec.Process (isProcess)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..), claimType)
import Dfreview.Types.Evidence (MapStatus (..), Mapping (..))
import Dfreview.Types.Milestone (Criterion (..))
import Dfreview.Types.Sandbox (QueuedRun (..), RunTemplate (..))
import Dfreview.Verify.Claims (onlySearchesMade, verifyClaim)
import Dfreview.Verify.Sources (Facts (..), Sources (..))

-- The claim ----------------------------------------------------------

-- | One form for each kind of claim, as the model writes it: what the source
-- is, and the JSON of a claim on it. The model has nothing else to learn the
-- forms from, so the description of @record_claim@ shows them all.
claimForms :: [(Text, Text)]
claimForms =
  [ ("Lines of a file at the delivered commit", "{\"type\":\"TEXT_AT_REF\",\"repo\":\"owner/name\",\"path\":\"src/lib.rs\",\"start_line\":10,\"end_line\":24}")
  , ("A path that is, or is not, in the delivered commit", "{\"type\":\"FILE_AT_REF\",\"repo\":\"owner/name\",\"path\":\"LICENSE\",\"present\":true}")
  , ("A name that occurs, or occurs nowhere, in the delivered code", "{\"type\":\"NAME_AT_REF\",\"repo\":\"owner/name\",\"name\":\"submit_and_wait\",\"present\":true}")
  , ("A version on a registry (npm, crates or pypi)", "{\"type\":\"PACKAGE_AT_DATE\",\"ecosystem\":\"crates\",\"name\":\"serde\",\"version\":\"1.0.0\"}")
  , ("A release or tag that a delivered repository has, or has not", "{\"type\":\"RELEASE_AT_DATE\",\"repo\":\"owner/name\",\"tag\":\"v0.1.0\",\"present\":true}")
  , ("The outcome of a run in the test environment, by its id", "{\"type\":\"RUN_RESULT\",\"run_id\":\"a1\"}")
  , ("Lines of a run's log", "{\"type\":\"RUN_LINES\",\"run_id\":\"a1\",\"start_line\":120,\"end_line\":140}")
  , ("A quote on a web page you read", "{\"type\":\"URL_TEXT\",\"url\":\"https://example.org/docs\",\"quote\":\"the words as the page shows them\"}")
  , ("Lines of a delivery comment, by the comment's id (0 is the issue body)", "{\"type\":\"REPORT_TEXT\",\"comment\":0,\"start_line\":13,\"end_line\":15}")
  , ("Lines of the issue body or of the proposal (source: issue or proposal)", "{\"type\":\"SPEC_TEXT\",\"source\":\"proposal\",\"start_line\":40,\"end_line\":44}")
  , ("A value in a Scan answer, by request path and JSON pointer", "{\"type\":\"SCAN_FACT\",\"path\":\"/v0/dso\",\"pointer\":\"/dso_party_id\"}")
  , ("A code check, by its finding id", "{\"type\":\"CODE_CHECK\",\"finding\":\"1e4bb1\"}")
  , ("Why an item cannot be verified, with the ids of the searches you made", "{\"type\":\"NOT_VERIFIABLE\",\"reason\":\"NEEDS_SHARED_NETWORK\",\"searched\":[]}")
  ]

-- | Record a fact the model will rely on; code opens the source and accepts or refuses it.
recordClaimTool :: Tool AgentState
recordClaimTool =
  toolOf
    "record_claim"
    ( "Record a fact you will rely on. Give its location as the JSON of a claim in the field claim; code opens the source and returns what it read, or why it refused. One form for each kind of source:\n"
        <> T.unlines [source <> ": " <> form | (source, form) <- claimForms]
    )
    ["claim"]
    False
    ( \state input -> case jsonField input "claim" of
        Left why -> pure (state, failure ("not a claim: " <> why))
        Right claim -> do
          outcome <- case unopenedPage state claim of
            Just why -> pure (Left why)
            Nothing -> verifyClaim (agentSources state) (agentFacts state) claim
          pure $ case outcome >>= onlySearchesMade (agentSearches state) of
            Left why -> (state, refusal why)
            Right verified ->
              ( state{agentClaims = Map.insert (claimId verified) verified (agentClaims state)}
              , object
                  [ "claim" .= claimId verified
                  , "type" .= claimType (claimInput verified)
                  , "trust" .= trustWord (claimTrust verified)
                  , "standing" .= standingWord (claimStanding verified)
                  , "summary" .= modelSummary verified
                  ]
              )
    )

-- | A claim's summary as the model reads it in the answer. A summary that
-- holds text from outside comes in a data block, with the origin that says
-- whose word it is. A code check's names what the check looked at, such as
-- an address the report gives; that of a name the code holds gives the
-- path of a file that holds it; a Scan fact's gives the value found there.
-- The others, and that of a name the code does not hold, have only what
-- the model named and the bot's own words.
modelSummary :: VerifiedClaim -> Text
modelSummary claim = case claimInput claim of
  CodeCheck{} -> dataBlock "team" summary
  NameAtRef _ _ True -> dataBlock "code" summary
  ScanFact{} -> dataBlock "scan" summary
  NameAtRef _ _ False -> summary
  TextAtRef{} -> summary
  FileAtRef{} -> summary
  PackageAtDate{} -> summary
  ReleaseAtDate{} -> summary
  RunResult{} -> summary
  RunLines{} -> summary
  UrlText{} -> summary
  ReportText{} -> summary
  SpecText{} -> summary
  NotVerifiable{} -> summary
  where
    summary = claimSummary claim

-- | Why the page a claim quotes is not one that @read_page@ opens, or 'Nothing'.
unopenedPage :: AgentState -> ClaimInput -> Maybe Text
unopenedPage state = \case
  UrlText url _ -> do
    why <- pageRefusal (agentFacts state) (agentPageLinks state) url
    pure ("a URL_TEXT claim quotes a page that read_page opens, and it does not open " <> url <> ": " <> why)
  _ -> Nothing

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

-- | What becomes of a run the model asks for, as the description of
-- @request_run@ and its answer say it.
runNote :: Text
runNote = "The run is queued: if it starts, the next pass reads its log with read_run_log and cites it with RUN_RESULT"

-- | Ask the test environment to build, test or run the delivered code.
requestRunTool :: Tool AgentState
requestRunTool =
  toolOf
    "request_run"
    ( "Build, test or run the delivered code in the test environment. Only the pass that gives the first verdicts asks for runs: in a later pass this tool refuses. "
        <> runNote
        <> ". The templates:\n"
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
            , "note" .= (runNote <> "; this pass cannot.")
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
    "Say where the delivery report gives the evidence for one item. status: evidence | statement | not_delivered | private | none. claims: the ids of accepted claims, separated by spaces."
    ["item", "status", "claims"]
    True
    ( \state input ->
        let item = textField input "item"
            claims = T.words (textField input "claims")
            facts = agentFacts state
            items = map criterionId (criteriaOf state)
         in pure $ case mapStatusOf (textField input "status") of
              Nothing -> (state, failure "unknown status")
              Just status
                | item `notElem` items -> (state, refusal ("no criterion " <> item <> " among the items to map (" <> sentenceList items <> ")"))
                | status == MapNone && not (null claims) -> (state, refusal "none cites no claims")
                | otherwise ->
                    let mapping = Mapping{mappingItem = item, mappingStatus = status, mappingClaims = claims}
                     in case judgeMapping (factsContext facts) (factsChecks facts) (agentClaims state) mapping of
                          Left why -> (state, refusal why)
                          Right () -> (setEvidence item mapping state, accepted)
    )

-- | End the evidence pass, refused while a criterion that needs evidence
-- has no status: it would read as one that the report gives none for.
finishMapTool :: Tool AgentState
finishMapTool = finishTool{toolRun = finish}
  where
    finish state input = case unmapped (criteriaOf state) (agentMappings state) of
      [] -> toolRun finishTool state input
      items -> pure (state, refusal ("no status yet for " <> sentenceList items <> ": call set_evidence for each, with status none where the report gives nothing"))

-- | The ids of the criteria that a map gives no status yet. One that only
-- says how the Fund decides needs none.
unmapped :: [Criterion] -> [Mapping] -> [Text]
unmapped criteria mappings =
  [criterionId c | c <- criteria, criterionId c `notElem` map mappingItem mappings, not (isProcess (criterionText c))]

-- | End the pass.
finishTool :: Tool AgentState
finishTool =
  toolOf
    "finish"
    "End this pass, once every item has what its prompt asks for."
    []
    True
    (\state _ -> pure (state{agentFinished = True}, accepted))
