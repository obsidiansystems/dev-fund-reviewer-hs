-- | The tools that decide: recording a claim, asking for a run, mapping an
-- item's evidence, dropping an ask, and ending the pass. Each one runs what
-- it decides through the code's own checkers
-- ('Dfreview.Verify.Claims.verifyClaim',
-- 'Dfreview.Evidence.Artifacts.judgeMapping',
-- 'Dfreview.Evidence.Artifacts.judgeDrop',
-- 'Dfreview.Verify.Wording.checkSentence') and answers with the refusal
-- when code does not accept it.
module Dfreview.Agent.Tools.Decide
  ( recordClaimTool
  , claimForms
  , requestRunTool
  , citedStep
  , setEvidenceTool
  , dropAskTool
  , finishMapTool
  , finishClaimsTool
  , finishTool
  ) where

import Control.Monad (unless, when)
import Data.Aeson (Value, object, (.=))
import Data.Char (isSpace)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Pass (Tool (..))
import Dfreview.Agent.RunSettings (unsetSettings)
import Dfreview.Agent.State (AgentState (..), dropAsk, nextRunId, queueRun, sameRun, setEvidence)
import Dfreview.Agent.Tools.Common (accepted, block, jsonField, readingOrigin, textField, toolOf)
import Dfreview.Agent.Tools.Read (pageRefusal)
import Dfreview.Agent.Tools.Verdicts (criteriaOf)
import Dfreview.Agent.Wire (failure, refusal)
import Dfreview.Checks.Repos (sameRepo)
import Dfreview.Evidence.Artifacts (judgeDrop, judgeMapping)
import Dfreview.Evidence.Checklist (ChecklistItem (..))
import Dfreview.Evidence.Decide (Ask (..))
import Dfreview.Json (enumWord)
import Dfreview.Markdown (visible, withoutEndMarks)
import Dfreview.Sandbox.Project (folderCap, holds, packageCap)
import Dfreview.Sandbox.Templates (checkLocalnet, describeTemplates, localnetExports, scriptPath, templateCommand)
import Dfreview.Spec.Process (isProcess, restatesDeliverables)
import Dfreview.Text (joinedLines, sentenceList)
import Dfreview.Types.Claim (ClaimInput (..), SpecDoc (..), VerifiedClaim (..), claimType, quotedPage, reasonCode)
import Dfreview.Types.Evidence (DroppedAsk (..), MapStatus (..), Mapping (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), Proposal (..), ReportComment (..), Spec (..), Target (..), commentWithId)
import Dfreview.Types.Sandbox (QueuedRun (..), RunTemplate (..))
import Dfreview.Types.Verdict (ItemVerdict (..))
import Dfreview.Verify.Claims (onlySearchesMade, verifyClaim)
import Dfreview.Verify.Claims.Common (lineLimit, shownSource, targetOf)
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Dfreview.Verify.Wording (checkSentence)
import System.FilePath (normalise)

-- The claim ----------------------------------------------------------

-- | One form for each kind of claim, as the model writes it: what the source
-- is, and the JSON of a claim on it. The model has nothing else to learn the
-- forms from, so the description of @record_claim@ shows them all.
claimForms :: [(Text, Text)]
claimForms =
  [ (mostLinesOf "a file at the delivered commit", "{\"type\":\"TEXT_AT_REF\",\"repo\":\"owner/name\",\"path\":\"src/lib.rs\",\"start_line\":10,\"end_line\":24}")
  , ("A path that is, or is not, in the delivered commit", "{\"type\":\"FILE_AT_REF\",\"repo\":\"owner/name\",\"path\":\"LICENSE\",\"present\":true}")
  , ("A name that occurs, or occurs nowhere, in the delivered code", "{\"type\":\"NAME_AT_REF\",\"repo\":\"owner/name\",\"name\":\"submit_and_wait\",\"present\":true}")
  , ("A version that a registry (npm, crates or pypi) has, or has not (an empty version stands for the package itself)", "{\"type\":\"PACKAGE_AT_DATE\",\"ecosystem\":\"crates\",\"name\":\"serde\",\"version\":\"1.0.0\",\"present\":true}")
  , ("A release or tag that a delivered repository has, or has not", "{\"type\":\"RELEASE_AT_DATE\",\"repo\":\"owner/name\",\"tag\":\"v0.1.0\",\"present\":true}")
  , ("The outcome of a run in the test environment, by its id", "{\"type\":\"RUN_RESULT\",\"run_id\":\"a1\"}")
  , (mostLinesOf "a run's log", "{\"type\":\"RUN_LINES\",\"run_id\":\"a1\",\"start_line\":120,\"end_line\":140}")
  , ("A quote on a web page you read that only tells about the work", "{\"type\":\"URL_TEXT\",\"url\":\"https://example.org/docs\",\"quote\":\"the words as the page shows them\"}")
  , ("A quote on a web page you read that is itself what an item asks for, such as a hosted manual, a live service, an article, or another project's repository, merged pull request or page that shows an integration or a use (no page of the Fund's repository or of a delivered one)", "{\"type\":\"DELIVERED_PAGE\",\"url\":\"https://docs.example.org\",\"quote\":\"the words that show the part asked for\"}")
  , (mostLinesOf "the delivery report or of another comment of the grantee's, by the comment's id (0 is the issue body)", "{\"type\":\"REPORT_TEXT\",\"comment\":0,\"start_line\":13,\"end_line\":15}")
  , (mostLinesOf "a comment that another account posted before the report (that account's word), by the comment's id", "{\"type\":\"COMMENT_TEXT\",\"comment\":123456,\"start_line\":1,\"end_line\":4}")
  , (mostLinesOf "the issue body or of the proposal (source: issue or proposal)", "{\"type\":\"SPEC_TEXT\",\"source\":\"proposal\",\"start_line\":40,\"end_line\":44}")
  , ("A value in a Scan answer, by request path and JSON pointer", "{\"type\":\"SCAN_FACT\",\"path\":\"/v0/dso\",\"pointer\":\"/dso_party_id\"}")
  , ("A code check, by its finding id", "{\"type\":\"CODE_CHECK\",\"finding\":\"1e4bb1\"}")
  , ("Why an item cannot be verified (reason: " <> reasons <> "), with the ids of the searches you made. NEEDS_CREDENTIALS says that an account or a key would show the item, also when the report links no repository. PRIVATE_REPOSITORY says that only code or a document would show it and that the review can read no repository for it. NEEDS_BROWSER says that only a person with a browser can read or watch what would show it: a page that needs scripts, a recording or a picture", "{\"type\":\"NOT_VERIFIABLE\",\"reason\":\"NEEDS_SHARED_NETWORK\",\"searched\":[]}")
  ]
  where
    mostLinesOf source = "At most " <> T.pack (show lineLimit) <> " lines, both ends included, of " <> source
    reasons = T.intercalate ", " (map reasonCode [minBound .. maxBound])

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
                  , "trust" .= claimTrust verified
                  , "standing" .= claimStanding verified
                  , "summary" .= block readingOrigin (claimSummary verified)
                  ]
              )
    )

-- | Why the page a claim quotes is not one that @read_page@ opens, or 'Nothing'.
unopenedPage :: AgentState -> ClaimInput -> Maybe Text
unopenedPage state claim = do
  url <- quotedPage claim
  why <- pageRefusal (agentFacts state) (agentAddresses state) url
  pure ("a " <> claimType claim <> " claim quotes a page that read_page opens, and it does not open " <> url <> ": " <> why)

-- The run ------------------------------------------------------------

-- | The most runs one review may ask for.
runLimit :: Int
runLimit = 4

-- | The template a tool input names, read without case, or 'Nothing'.
templateOf :: Text -> Maybe RunTemplate
templateOf name = find ((== T.toLower name) . enumWord) [minBound .. maxBound]

-- | Why a run cannot be what the repository holds, when the files read
-- for this review show that: a script that is not in the repository.
-- The test host checks the build files itself when it plans the run.
absentScript :: AgentState -> Text -> RunTemplate -> [Text] -> Maybe Text
absentScript state repo template args = case (template, args) of
  (RepoScript, path : _) -> case (scriptPath path, sourceFiles (agentSources state) repo) of
    (Just clean, Just paths)
      | T.unpack clean `elem` paths -> Nothing
      | otherwise -> Just (clean <> " is not a file of " <> repo <> " at the delivered commit")
    (_, Nothing) -> Just (notRead repo)
    (Nothing, _) -> Just "give the path of a shell script in the repository"
  _ -> Nothing

-- | Why a run of a repository is refused that is not a delivered one, or
-- whose files this review could not read.
notRead :: Text -> Text
notRead repo = repo <> " is not a delivered repository that this review read"

-- | What becomes of a run the model asks for, as the description of
-- @request_run@ and its answer say it.
runNote :: Text
runNote = "The run is queued: if it starts, the next pass reads its log with read_run_log and cites it with RUN_RESULT"

-- | The text a run's step cites, as a claim on it reads it and without
-- what it hides from a reader: a file of the run's repository, a comment of
-- the grantee's or the proposal.
stepText :: AgentState -> Text -> ClaimInput -> IO (Maybe Text)
stepText state repo = \case
  TextAtRef _ path _ _ -> either (const Nothing) Just <$> shownSource (agentSources state) repo path
  ReportText comment _ _ -> pure (visible . reportBody <$> commentWithId context comment)
  SpecText ProposalText _ _ -> pure (visible . proposalText <$> specProposal (contextSpec context))
  _ -> pure Nothing
  where
    context = factsContext (agentFacts state)

-- | The line a run with arguments follows, or why the run is refused. A
-- run without arguments is the toolchain's own command and follows none.
-- Any other cites, as its step, one line of a file of the run's
-- repository, of a comment of the grantee's or of the proposal, numbered as a
-- claim on that line is, and read with the lines that a backslash joins to
-- it. One of its template's 'toolWords' and each argument must be a word of
-- that line; the folder of a Daml package may also be named by a path in
-- it. The text given is that file, comment or proposal, as 'stepText' reads
-- it.
citedStep :: QueuedRun -> Maybe ClaimInput -> Maybe Text -> Either Text (Maybe ClaimInput)
citedStep run step text
  | null args = Right Nothing
  | otherwise = do
      number <- case rangeOf =<< step of
        Just (from, to) | from == to -> Right from
        _ -> Left citeOne
      whole <- maybe (Left "the step cites a text this review has not read") Right text
      line <- maybe (Left (noLine number)) Right (lookup number (numbered whole))
      let held = wordsOf line
          missing = [what | (what, named) <- needed, not (any named held)]
      unless (null missing) $ Left (notHeld missing)
      Right step
  where
    args = queuedArgs run
    tools = toolWords (queuedTemplate run)
    -- each line by its number, with the lines that a backslash joins to it
    numbered = zip [1 ..] . concatMap (\parts -> T.unwords parts <$ parts) . joinedLines
    -- what a word of the line must name: the template's tool, if it has a name, and each argument
    needed = [(T.intercalate " or " tools, (`elem` tools)) | not (null tools)] <> [(arg, names arg) | arg <- args]
    -- a path in the folder of a Daml package, such as that of its archive, names the folder
    names arg word = word == arg || (isDaml && holds (path arg) (path word))
    isDaml = "dpm" `elem` tools
    path = normalise . T.unpack
    rangeOf = \case
      TextAtRef repo _ from to | sameRepo repo (queuedRepo run) -> Just (from, to)
      ReportText _ from to -> Just (from, to)
      SpecText ProposalText from to -> Just (from, to)
      _ -> Nothing
    noLine number = "line " <> T.pack (show number) <> " is not in the text the step cites"
    notHeld missing =
      "not a word of the cited line: "
        <> T.intercalate ", " missing
        <> "; cite the line that tells a reader to run this, with each argument as it stands there"
    citeOne =
      "give as step the one line that tells a reader to run this: a REPORT_TEXT claim, a SPEC_TEXT claim on the proposal"
        <> " or a TEXT_AT_REF claim on a file of this repository, with start_line and end_line the same"

-- | The names a line runs a template's tool by. The line a run with
-- arguments cites must hold one of them as a word, since a line of the
-- build's own files can hold every argument and tell no reader to run it,
-- as a target's rule in the Makefile, a script's entry in @package.json@,
-- a module of @go.mod@ or an alias of @.cargo/config.toml@ does. A shell
-- script is run by its path, its first argument, and needs no other name.
toolWords :: RunTemplate -> [Text]
toolWords = \case
  NodeScript -> ["npm", "pnpm", "yarn"]
  CargoTest -> ["cargo"]
  CargoBuild -> ["cargo"]
  CargoRun -> ["cargo"]
  GoTest -> ["go"]
  Pytest -> ["pytest"]
  DamlTest -> ["dpm", "daml"]
  DamlBuild -> ["dpm", "daml"]
  DamlScript -> ["dpm", "daml"]
  MavenTest -> ["mvn", "./mvnw"]
  GradleTest -> ["gradle", "./gradlew"]
  SbtTask -> ["sbt"]
  CabalTest -> ["cabal"]
  MakeTarget -> ["make"]
  RepoScript -> []

-- | The words of a line, as 'citedStep' looks for an argument: what stands
-- between white space, quotes, brackets and the shell's separators, also
-- without the punctuation of a sentence after it, and the parts of such a
-- word on either side of an @=@.
wordsOf :: Text -> [Text]
wordsOf = concatMap spellings . T.split apart
  where
    apart c = isSpace c || c `elem` ("`'\"“”‘’()[]{}<>|&;*" :: String)
    spellings word = word : bare : T.splitOn "=" bare
      where
        bare = withoutEndMarks word

-- | Ask the test environment to build, test or run the delivered code.
requestRunTool :: Tool AgentState
requestRunTool =
  toolOf
    "request_run"
    ( "Build, test or run the delivered code in the test environment. "
        <> "The review runs the plain build and test commands of each delivered repository by itself, such as `cargo test --workspace`, "
        <> "`go test ./...` or `dpm build && dpm test` in its root, and for Daml in every package that multi-package.yaml lists, "
        <> ("or in up to " <> T.pack (show packageCap) <> " packages in its folders when the root holds no Daml project, ")
        <> ("and in up to " <> T.pack (show folderCap) <> " projects of the other kinds in its folders when the root holds no project, ")
        <> "so do not ask for one of these again. "
        <> "Its `cargo test` has --all-features only where a workflow of the repository tests all packages with it. "
        <> "Ask for one only when the team's flags cover more code or tests, as --all-features does, with localnet for tests that skip without a node, "
        <> "or for the tests that the review leaves out: when a root holds projects of two or more of Node.js, Rust, Python and Go, it runs only the first in this order. "
        <> ("Ask for the other steps the team describes, at most " <> T.pack (show runLimit) <> " runs in all. ")
        <> "The same run asked for again, with other pairs in env, takes the place of the first and does not count as another. "
        <> "Only the pass that gives the first verdicts asks for runs: in a later pass this tool refuses. "
        <> runNote
        <> ". The templates:\n"
        <> describeTemplates
    )
    ["repo", "template", "args", "localnet", "env", "step"]
    False
    ( \state input -> do
        let asked = textField input "repo"
            step = either (const Nothing) Just (jsonField input "step")
        case targetOf (agentFacts state) asked of
          Nothing -> pure (state, failure (notRead asked))
          Just target -> do
            let repo = targetRepo target
            text <- maybe (pure Nothing) (stepText state repo) step
            case queue state repo input step text of
              Left why -> pure (state, failure why)
              Right (queued, run) -> (queued,) . runAnswer state run <$> unsetSettings (agentSources state) run
    )
  where
    queue state repo input step text = do
      let name = textField input "template"
          args = T.words (textField input "args")
          runs = agentQueued state
      template <- maybe (Left ("unknown template " <> name)) Right (templateOf name)
      _ <- templateCommand template args
      maybe (Right ()) Left (absentScript state repo template args)
      localnet <- case T.toLower (textField input "localnet") of
        "true" -> Right True
        "false" -> Right False
        "" -> Right False
        word -> Left ("localnet is true, false or empty, not " <> word)
      checkLocalnet template localnet
      variables <- mapM pairOf (T.words (textField input "env"))
      _ <- localnetExports variables
      unless (localnet || null variables) $ Left "only a run on LocalNet sets variables: give localnet true"
      unless (agentRunsOpen state) $ Left "no runs are taken any more in this review"
      let fresh =
            QueuedRun
              { queuedId = nextRunId runs
              , queuedRepo = repo
              , queuedTemplate = template
              , queuedArgs = args
              , queuedLocalnet = localnet
              , queuedEnv = variables
              }
          earlier = find (sameRun fresh) runs
          run = fresh{queuedId = queuedId (fromMaybe fresh earlier)}
      when (isNothing earlier && length runs >= runLimit) $ Left ("at most " <> T.pack (show runLimit) <> " runs per review")
      cited <- citedStep run step text
      Right (queueRun run cited state, run)
    -- One NAME=VARIABLE pair of the env field.
    pairOf word = case T.breakOn "=" word of
      (name, rest) | not (T.null name), Just source <- T.stripPrefix "=" rest -> Right (name, source)
      _ -> Left (word <> " is not a NAME=VARIABLE pair")

-- | The answer to a run, given the state before it is queued and what
-- 'unsetSettings' says of it: its id, whether it takes the place of the same
-- run asked for before, what becomes of it, and what it leaves unset.
runAnswer :: AgentState -> QueuedRun -> Maybe Text -> Value
runAnswer state QueuedRun{queuedId = ident} unset =
  object $
    [ "run_id" .= ident
    , "note" .= (replacing <> runNote <> "; this pass cannot.")
    ]
      <> ["unset" .= settings | Just settings <- [unset]]
  where
    replacing
      | ident `elem` map queuedId (agentQueued state) = "This takes the place of the same run that you asked for before. "
      | otherwise = ""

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

-- | Say where the delivery report, or another comment of the grantee's,
-- gives the evidence for one item.
setEvidenceTool :: Tool AgentState
setEvidenceTool =
  toolOf
    "set_evidence"
    "Say where the delivery report, or another comment of the grantee's, gives the evidence for one item. status: evidence | statement | not_delivered | private | none. claims: the ids of accepted claims, separated by spaces."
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

-- | Drop an ask that the team need not answer, with a sentence for the
-- comment that says why. The pass is shown only the asks that do not stop
-- the review, so a wrong drop starts nothing.
dropAskTool :: Tool AgentState
dropAskTool =
  toolOf
    "drop_ask"
    "Say that the report need not add what one of the asks names. item: the ask's id. reason: one plain sentence that tells the grantee why. claims: the ids of accepted claims that show it, separated by spaces."
    ["item", "reason", "claims"]
    True
    ( \state input ->
        let item = textField input "item"
            reason = textField input "reason"
            claims = T.words (textField input "claims")
         in pure $ case find ((== item) . itemId) (map askItem (agentAsks state)) of
              Nothing -> (state, refusal ("no ask " <> item <> " among those of this review"))
              Just asked -> case judgeDrop asked (agentClaims state) claims >> checkSentence reason of
                Left why -> (state, refusal why)
                Right () -> (dropAsk DroppedAsk{droppedItem = item, droppedReason = reason, droppedClaims = claims} state, accepted)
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
-- says how the Fund decides, or only asks for the deliverables that the
-- milestone lists, needs none.
unmapped :: [Criterion] -> [Mapping] -> [Text]
unmapped criteria mappings =
  [ criterionId c
  | c <- criteria
  , criterionId c `notElem` map mappingItem mappings
  , not (isProcess (criterionText c) || restatesDeliverables criteria c)
  ]

-- The end of a pass --------------------------------------------------

-- | End the first pass. The first call is refused while there are claims
-- that no verdict or heads-up cites, and names them, since the comment
-- would leave out without a word what they show. The next call ends the
-- pass, and so does the first one at a limit ('agentFinishEnds').
finishClaimsTool :: Tool AgentState
finishClaimsTool = finishTool{toolRun = finish}
  where
    finish state input
      | agentFinishEnds state || null left = toolRun finishTool state input
      | otherwise = pure (state{agentFinishEnds = True}, refusal (asking left))
      where
        left = [claim | claim <- Map.elems (agentClaims state), claimId claim `notElem` cited]
        cited = concatMap verdictClaims (agentVerdicts state)
    asking claims =
      "no verdict or heads-up cites:\n"
        <> T.unlines [claimId claim <> ": " <> block readingOrigin (claimSummary claim) | claim <- claims]
        <> "put what a claim shows into an item's reason only where the item's words name it, and cite the claim there; "
        <> "leave the others uncited, then call finish again"

-- | End the pass.
finishTool :: Tool AgentState
finishTool =
  toolOf
    "finish"
    "End this pass, once every item has what its prompt asks for."
    []
    True
    (\state _ -> pure (state{agentFinished = True}, accepted))
