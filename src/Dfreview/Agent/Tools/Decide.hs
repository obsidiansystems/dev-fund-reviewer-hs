-- | The tools that decide: recording a claim, asking for a run, mapping an
-- item's evidence, setting, confirming and revising a verdict, and ending
-- the pass. Each one runs what it decides through the code's own checkers
-- — 'Dfreview.Verify.Claims.verifyClaim', 'Dfreview.Evidence.Artifacts.judgeMapping',
-- 'Dfreview.Verify.Verdicts.checkVerdict' — and answers with the refusal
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

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Maybe (mapMaybe)
import Dfreview.Agent.Loop (Tool (..))
import Dfreview.Agent.State (AgentState (..), confirmVerdict, queueRun, reviseVerdict, setEvidence, setVerdict)
import Dfreview.Types.Claim (Reason (..))
import Dfreview.Agent.Tools.Read (textField, toolOf)
import Dfreview.Evidence.Artifacts (judgeMapping)
import Dfreview.Verify.Sources (Facts (..))
import Dfreview.Sandbox.Templates (templateCommand)
import Dfreview.Types.Claim (ClaimInput (..), Trust (..), Standing (..), VerifiedClaim (..), claimType)
import Dfreview.Types.Check (Check (..), findingId)
import Dfreview.Types.Evidence (MapStatus (..), Mapping (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), Spec (..))
import Dfreview.Types.Sandbox (QueuedRun (..), RunTemplate (..))
import Dfreview.Types.Verdict (ItemVerdict (..))
import Dfreview.Verify.Claims (verifyClaim)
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

-- | Read a tool's input as a domain value, or why it is not one.
parsed :: FromJSON a => Value -> Either Text a
parsed value = either (Left . T.pack) Right (eitherDecodeStrict' (BL.toStrict (encode value)))

-- | The words of a text, split on white space.
wordsOf :: Text -> [Text]
wordsOf = T.words

-- | Code does not accept the call, with the sentence that says why.
refusal :: Text -> Value
refusal why = object ["refused" .= why]

-- | An answer that failed, which the model reads as an error.
error_ :: Text -> Value
error_ why = object ["error" .= why]

-- The claim ----------------------------------------------------------

-- | The claim the model gave, read from the input's @claim@ field.
claimOf :: Value -> Either Text ClaimInput
claimOf input = parsed (textToValue (textField input "claim"))
  where
    textToValue text = either (const Null) id (eitherDecodeStrict' (TE.encodeUtf8 text))

-- | Record a fact the model will rely on; code opens the source and accepts or refuses it.
recordClaimTool :: Tool AgentState
recordClaimTool =
  toolOf
    "record_claim"
    "Record a fact you will rely on. Give its location as the JSON of a claim in the field claim; code opens the source and returns what it read, or why it refused."
    ["claim"]
    False
    ( \state input -> case claimOf input of
        Left why -> pure (state, error_ ("not a claim: " <> why))
        Right claim -> do
          outcome <- verifyClaim (agentSources state) (agentFacts state) claim
          pure $ case outcome of
            Left why -> (state, refusal why)
            Right verified ->
              ( state {agentClaims = Map.insert (claimId verified) verified (agentClaims state)}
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

-- | The template a tool input names, read without case, or 'Nothing'.
templateOf :: Text -> Maybe RunTemplate
templateOf name =
  find ((== T.toLower name) . T.toLower . templateWord) [minBound .. maxBound]
  where
    templateWord = \case
      NodeScript -> "node_script"
      CargoTest -> "cargo_test"
      CargoBuild -> "cargo_build"
      GoTest -> "go_test"
      Pytest -> "pytest"
      DamlTest -> "daml_test"
      MavenTest -> "maven_test"
      GradleTest -> "gradle_test"

-- | Ask the test environment to build or test the delivered code.
requestRunTool :: Tool AgentState
requestRunTool =
  toolOf
    "request_run"
    "Build or test the delivered code in the test environment. The run is queued: the next pass reads its log with read_run_log and cites it with RUN_RESULT."
    ["repo", "template", "args", "localnet"]
    False
    ( \state input ->
        let repo = textField input "repo"
            args' = wordsOf (textField input "args")
            localnet = textField input "localnet" == "true"
         in case ( templateOf (textField input "template")
                 , templateCommandRunner (textField input "template") args'
                 ) of
              (Nothing, _) -> pure (state, error_ "unknown template")
              (Just _, Left why) -> pure (state, error_ why)
              (Just template, Right _) ->
                let runs = agentQueued state
                 in if length runs >= 4
                      then pure (state, error_ "at most 4 runs per review")
                      else
                        if not (agentRunsOpen state)
                          then pure (state, error_ "no runs are taken any more in this review")
                          else
                            let ident = nextRunId runs
                             in pure
                                  ( queueRun (QueuedRun ident repo template args' localnet) state
                                  , object
                                      [ "run_id" .= ident
                                      , "note" .= ("The run is queued: the next pass reads its log with read_run_log and cites it with RUN_RESULT; this pass cannot." :: Text)
                                      ]
                                  )
    )

templateCommandRunner :: Text -> [Text] -> Either Text Text
templateCommandRunner name args' = case templateOf name of
  Nothing -> Left "unknown template"
  Just template -> templateCommand template args'

nextRunId :: [QueuedRun] -> Text
nextRunId queued = T.pack ("a" <> show (length queued + 1))

-- The evidence map ---------------------------------------------------

-- | The map status a tool input names.
mapStatusOf :: Text -> Maybe MapStatus
mapStatusOf name = find ((== T.toLower name) . T.toLower . statusWord) [minBound .. maxBound]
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
            claims = wordsOf (textField input "claims")
         in case mapStatusOf (textField input "status") of
              Nothing -> pure (state, error_ "unknown status")
              Just status
                | status == MapNone && not (null claims) ->
                    pure (state, refusal "none cites no claims")
                | otherwise ->
                    let mapping = Mapping item status claims
                        accepted = agentClaims state
                        checks = factsChecks (agentFacts state)
                        context = factsContext (agentFacts state)
                     in case judgeMapping context checks accepted mapping of
                          Left why -> pure (state, refusal why)
                          Right () -> pure (setEvidence item mapping state, object ["ok" .= True])
    )

-- The verdicts -------------------------------------------------------

-- | Read an ItemVerdict from the input's JSON.
verdictInput :: Value -> Either Text ItemVerdict
verdictInput input = parsed (textToValue (textField input "verdict"))
  where
    textToValue text = either (const Null) id (eitherDecodeStrict' (TE.encodeUtf8 text))

-- | Why the runs pass does not record this verdict change, or 'Nothing'.
runsRefusal :: [Check] -> Map.Map Text VerifiedClaim -> Map.Map Text ItemVerdict -> ItemVerdict -> Maybe Text
runsRefusal checks claims standing now
  | not (Map.member (verdictItem now) standing) = Nothing
  | any (ofRun checks) (mapMaybe (`Map.lookup` claims) (verdictClaims now)) = Nothing
  | otherwise =
      Just
        ( "this pass sets again only a verdict that the runs change, and "
            <> verdictItem now
            <> " stands as the earlier pass left it: cite the RUN_RESULT, RUN_LINES or MS-RUN code check the change rests on, or leave it as it is"
        )
ofRun :: [Dfreview.Types.Check.Check] -> VerifiedClaim -> Bool
ofRun checks claim = case claimInput claim of
  RunResult {} -> True
  RunLines {} -> True
  CodeCheck finding -> any ((== finding) . findingId) (filter ((== "MS-RUN") . checkRule) checks)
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
    ( \state input -> case verdictInput input of
        Left why -> pure (state, error_ ("not a verdict: " <> why))
        Right verdict ->
          case runsRefusal (factsChecks (agentFacts state)) (agentClaims state) (agentVerdicts state) verdict of
            Just why -> pure (state, refusal why)
            Nothing -> case checkVerdict (criteriaOf state) (agentClaims state) verdict of
              Left why -> pure (state, refusal why)
              Right () -> pure (setVerdict verdict state, object ["ok" .= True])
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
         in case Map.lookup item (agentVerdicts state) of
              Nothing -> pure (state, error_ ("no verdict for " <> item))
              Just _ -> pure (confirmVerdict item state, object ["ok" .= True])
    )

-- | Replace a verdict or heads-up you broke, with what broke the old one.
reviseVerdictTool :: Tool AgentState
reviseVerdictTool =
  toolOf
    "revise_verdict"
    "Replace a verdict or heads-up you broke. Give the new ItemVerdict as JSON in the field verdict, and one sentence on what broke the old one in the field why."
    ["verdict", "why"]
    True
    ( \state input -> case verdictInput input of
        Left why -> pure (state, error_ ("not a verdict: " <> why))
        Right verdict ->
          let why = textField input "why"
           in case checkVerdict (criteriaOf state) (agentClaims state) verdict of
                Left refused -> pure (state, refusal refused)
                Right () -> pure (reviseVerdict (verdictItem verdict) why verdict state, object ["ok" .= True])
    )

-- | End the pass.
finishTool :: Tool AgentState
finishTool =
  toolOf
    "finish"
    "End this pass, once every item has what its prompt asks for."
    []
    True
    (\state _ -> pure (state {agentFinished = True}, object ["ok" .= True]))
