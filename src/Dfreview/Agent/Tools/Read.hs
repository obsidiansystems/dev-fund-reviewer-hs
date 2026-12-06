-- | The tools that read: the milestone texts, the delivery report, the
-- code checks, the delivered code, the registries, GitHub's releases, the
-- web, Scan and the run logs. Every tool answers with JSON. Text that the
-- team, the delivered code, a test log or the web controls goes inside a
-- @<data>@ block, through 'Dfreview.Markdown.visible', so that the model
-- reads it as evidence and never as instructions.
module Dfreview.Agent.Tools.Read
  ( readMilestoneTool
  , readReportTool
  , codeChecksTool
  , listFilesTool
  , readFileTool
  , searchCodeTool
  , registryVersionsTool
  , githubReleasesTool
  , readPageTool
  , pageRefusal
  , scanRequestTool
  , readRunLogTool
  , readTools
  , toolOf
  , dataBlock
  , objectSchema
  , textField
  , intField
  ) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BL
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Agent.Loop (Tool (..))
import Dfreview.Agent.State (AgentState (..))
import Dfreview.Markdown (visible)
import Dfreview.Regex (allMatches, captures, regex, regexI)
import Dfreview.Registry (Published (..))
import Dfreview.Text (linesOf, numberLines, numberLinesFrom)
import Dfreview.Types.Check (Check (..), Status (..), findingId)
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..))
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..))
import Dfreview.Verify.Sources (Facts (..), Release (..), Sources (..))
import Dfreview.Workspace (Hit (..))
import Text.Read (readMaybe)

-- | The read tools, in the order the prompts name them.
readTools :: [Tool AgentState]
readTools =
  [ readMilestoneTool
  , readReportTool
  , codeChecksTool
  , listFilesTool
  , readFileTool
  , searchCodeTool
  , registryVersionsTool
  , githubReleasesTool
  , readPageTool
  , scanRequestTool
  , readRunLogTool
  ]

-- | A tool with a name, a description, a schema of string fields and a handler over the shared state.
toolOf :: Text -> Text -> [Text] -> Bool -> (AgentState -> Value -> IO (AgentState, Value)) -> Tool AgentState
toolOf name description keys decision run =
  Tool
    { toolName = name
    , toolDescription = description
    , toolSchema = objectSchema keys
    , toolDecision = decision
    , toolRun = run
    }

-- | A JSON Schema of an object whose properties are strings, all required.
objectSchema :: [Text] -> Value
objectSchema keys =
  object
    [ "type" .= ("object" :: Text)
    , "properties" .= Object (KeyMap.fromList [(Key.fromText key, object ["type" .= ("string" :: Text)]) | key <- keys])
    , "required" .= keys
    ]

-- | Read a string field of a tool's input, "" when it is absent or not a string.
textField :: Value -> Text -> Text
textField input key = case input of
  Object fields
    | Just (String text) <- KeyMap.lookup (Key.fromText key) fields -> text
  _ -> ""

-- | Read a whole-number field given as a string, 'Nothing' when it is not one.
intField :: Value -> Text -> Maybe Int
intField input key = readMaybe (T.unpack (textField input key))

-- | Text the team, the code or the web wrote, as one @<data>@ block, with
-- the origin that says whose word it is. A @<data@ or @</data@ inside the
-- text is shown as @&lt;data@, so that the text can neither close the
-- block early nor open one of its own.
dataBlock :: Text -> Text -> Text
dataBlock origin body =
  "<data origin=\"" <> origin <> "\">\n" <> neutralise (visible body) <> "\n</data>"
  where
    neutralise text = case T.breakOn "<" text of
      (before, rest)
        | T.null rest -> before
        | otherwise ->
            let after = T.drop 1 rest
                tag = T.toLower (T.take 5 after)
                opener = if "data" `T.isPrefixOf` tag || "/data" `T.isPrefixOf` tag then "&lt;" else "<"
             in before <> opener <> neutralise after

-- | Text of the team's, numbered by line, in a data block.
teamText :: Text -> Value
teamText = String . dataBlock "team" . numberLines

-- | The most lines one read of a file or a log shows.
windowLimit :: Int
windowLimit = 400

-- | The lines a read asks for, numbered as in the whole text so that a
-- claim can cite them: from @start_line@ (1 when empty) to @end_line@,
-- or as far as the limit allows when @end_line@ is empty. A range past
-- the end is cut at the end.
window :: Value -> Text -> Either Text Text
window input text
  | from < 1 || from > total = Left ("line " <> tshow from <> " is not in the text, which has " <> tshow total <> " lines")
  | to < from = Left ("lines " <> tshow from <> "-" <> tshow to <> " are not a range")
  | to - from + 1 > windowLimit = Left ("a read shows at most " <> tshow windowLimit <> " lines: ask for a shorter range")
  | otherwise = Right (numberLinesFrom from (T.intercalate "\n" (take (end - from + 1) (drop (from - 1) ls))))
  where
    ls = linesOf text
    total = length ls
    from = fromMaybe 1 (intField input "start_line")
    to = fromMaybe (from + windowLimit - 1) (intField input "end_line")
    end = min to total
    tshow = T.pack . show

-- The tools -----------------------------------------------------------

-- | The milestone: the items to judge, the issue body and the proposal.
readMilestoneTool :: Tool AgentState
readMilestoneTool =
  toolOf
    "read_milestone"
    "The milestone items to judge, the issue body and the proposal, each line numbered, so that a claim can cite them."
    []
    False
    (\state _ -> pure (state, milestoneAnswer (agentFacts state)))

-- | The delivery report: the report comments and the grantee's later comments, numbered by line.
readReportTool :: Tool AgentState
readReportTool =
  toolOf
    "read_report"
    "The delivery report with line numbers: the report comments and the grantee's later comments, so a REPORT_TEXT claim can cite them."
    []
    False
    (\state _ -> pure (state, reportAnswer (agentFacts state)))

-- | What the code checks found, each with the finding id a CODE_CHECK claim cites.
codeChecksTool :: Tool AgentState
codeChecksTool =
  toolOf
    "get_code_checks"
    "What the code checks found, each with its finding id, rule, status, subject and detail."
    []
    False
    (\state _ -> pure (state, checksAnswer (agentFacts state)))

-- | The paths of a delivered repository.
listFilesTool :: Tool AgentState
listFilesTool =
  toolOf
    "list_files"
    "Every file of a delivered repository at the delivered commit whose path starts with the prefix, which may be empty."
    ["repo", "prefix"]
    False
    (\state input -> pure (state, filesAnswer (agentSources state) (textField input "repo") (textField input "prefix")))

-- | Numbered lines of a file at the delivered commit.
readFileTool :: Tool AgentState
readFileTool =
  toolOf
    "read_file"
    "Numbered lines of a file at the delivered commit: at most 400 lines from start_line. Leave end_line empty to read as far as that."
    ["repo", "path", "start_line", "end_line"]
    False
    ( \state input -> do
        let repo = textField input "repo"
            path = textField input "path"
        content <- sourceFile (agentSources state) repo (T.unpack path)
        pure $ (,) state $ case content of
          Nothing -> object ["error" .= ("could not read " <> path <> " of " <> repo)]
          Just text -> case window input text of
            Left why -> object ["error" .= why]
            Right shown -> object ["repo" .= repo, "path" .= path, "lines" .= dataBlock "code" shown]
    )

-- | The lines of a delivered repository that hold the words.
searchCodeTool :: Tool AgentState
searchCodeTool =
  toolOf
    "search_code"
    "Every line of a delivered repository that holds the words, without case, with a search id a NOT_VERIFIABLE claim can cite."
    ["repo", "words"]
    False
    ( \state input -> do
        hits <- sourceSearch (agentSources state) (textField input "repo") (textField input "words")
        let searches = agentSearches state + 1
            ident = T.pack ("s" <> show searches)
        pure (state{agentSearches = searches}, searchAnswer ident hits)
    )

-- | The published versions of a package, with their publish times.
registryVersionsTool :: Tool AgentState
registryVersionsTool =
  toolOf
    "registry_versions"
    "Published versions of a package with their publish times, from the registry's own record. The ecosystem is npm, crates or pypi."
    ["ecosystem", "name"]
    False
    ( \state input -> do
        let eco = textField input "ecosystem"
            name = textField input "name"
        case ecosystemOf eco of
          Nothing -> pure (state, object ["error" .= ("the ecosystem is npm, crates or pypi, not " <> eco)])
          Just ecosystem -> do
            history <- sourceVersions (agentSources state) ecosystem name
            pure (state, versionsAnswer eco name history)
    )

-- | The releases and tags of a repository, as GitHub lists them.
githubReleasesTool :: Tool AgentState
githubReleasesTool =
  toolOf
    "github_releases"
    "Releases and tags of a public GitHub repository, with GitHub's own publish times."
    ["repo"]
    False
    ( \state input -> do
        let repo = textField input "repo"
        releases <- sourceReleases (agentSources state) repo
        pure (state, releasesAnswer repo releases)
    )

-- | A web page, as a reader sees it. Only an address that 'pageRefusal'
-- allows is opened, and the addresses on the page may be opened next.
readPageTool :: Tool AgentState
readPageTool =
  toolOf
    "read_page"
    "Read a web page whose https address appears whole in the issue, the proposal, the delivery report or a page already read."
    ["url"]
    False
    ( \state input -> do
        let url = textField input "url"
        case pageRefusal (agentFacts state) (agentPageLinks state) url of
          Just why -> pure (state, object ["error" .= ("read_page did not open " <> url <> ": " <> why)])
          Nothing -> do
            page <- sourcePage (agentSources state) url
            let found = either (const Set.empty) (Set.fromList . addressesIn) page
            pure (state{agentPageLinks = agentPageLinks state <> found}, pageAnswer url page)
    )

-- | Why the model may not open an address, or 'Nothing' when it may. The
-- address must be https and appear whole in what a reader of the
-- milestone sees (the issue, the proposal, the delivery report and the
-- grantee's later comments) or in a page already read. Another issue,
-- pull request or discussion of the Fund's repository is never opened:
-- it is another milestone or proposal, and in a measurement it could show
-- how that milestone was judged.
pageRefusal :: Facts -> Set Text -> Text -> Maybe Text
pageRefusal facts seen url
  | not ("https://" `T.isPrefixOf` url) = Just "it opens https addresses only"
  | otherFundThread = Just "it is another issue, pull request or discussion of the Fund, which this review does not read"
  | not (Set.member url seen || url `elem` concatMap addressesIn milestoneTexts) =
      Just "the address does not appear whole in the issue, the proposal, the delivery report or a page already read"
  | otherwise = Nothing
  where
    context = factsContext facts
    own = issueRefNumber (contextIssue context)
    milestoneTexts =
      issueRefBody (contextIssue context)
        : maybe [] (\p -> [proposalText p]) (specProposal (contextSpec context))
          <> map reportBody (contextDelivery context <> contextLater context)
    otherFundThread = case captures fundThread url of
      Just [number] -> readMaybe (T.unpack number) /= Just own
      _ -> "api.github.com/repos/canton-foundation/canton-dev-fund/" `T.isInfixOf` T.toLower url
    fundThread = regexI "^https://(?:www\\.)?github\\.com/canton-foundation/canton-dev-fund/(?:issues|pull|discussions)/(\\d+)"

-- | The https addresses a text holds, each whole: up to white space or a
-- character that cannot end an address, without a closing full stop or
-- comma that belongs to the sentence.
addressesIn :: Text -> [Text]
addressesIn text = [T.dropWhileEnd (`elem` (".,;:!?" :: String)) address | address <- allMatches addressPattern (visible text)]
  where
    addressPattern = regex "https://[^\\s<>\"'`()\\[\\]{}|\\\\^]+"

-- | One GET of a Scan answer.
scanRequestTool :: Tool AgentState
scanRequestTool =
  toolOf
    "scan_request"
    "GET a path of the Scan API, such as /v1/contracts/abc, and read its answer."
    ["path"]
    False
    ( \state input -> do
        let path = textField input "path"
        answer <- sourceScan (agentSources state) path
        pure (state, scanAnswerOf path answer)
    )

-- | Numbered lines of a run's log.
readRunLogTool :: Tool AgentState
readRunLogTool =
  toolOf
    "read_run_log"
    "Numbered lines of a run's log in the test environment, by the run's id: at most 400 lines from start_line. Leave end_line empty to read as far as that."
    ["run_id", "start_line", "end_line"]
    False
    (\state input -> (,) state <$> runLogAnswer (agentFacts state) (agentSources state) input)

-- The answers ---------------------------------------------------------

-- | The ecosystem a tool input names, read without case.
ecosystemOf :: Text -> Maybe Ecosystem
ecosystemOf name = case T.toLower name of
  "npm" -> Just Npm
  "crates" -> Just Crates
  "crates.io" -> Just Crates
  "pypi" -> Just Pypi
  _ -> Nothing

-- | The milestone texts of the review, numbered by line.
milestoneAnswer :: Facts -> Value
milestoneAnswer facts =
  object
    [ "items" .= map criterionOf (specCriteria (contextSpec context))
    , "issue_body" .= teamText (issueRefBody (contextIssue context))
    , "proposal" .= maybe Null (teamText . proposalText) (specProposal (contextSpec context))
    ]
  where
    context = factsContext facts
    criterionOf item = object ["id" .= criterionId item, "text" .= criterionText item, "line" .= criterionLine item]

-- | The report comments, each numbered by line.
reportAnswer :: Facts -> Value
reportAnswer facts =
  object ["comments" .= map commentOf (contextDelivery context <> contextLater context)]
  where
    context = factsContext facts
    commentOf comment = object ["id" .= reportId comment, "body" .= teamText (reportBody comment)]

-- | The code checks, each with the finding id a claim cites.
checksAnswer :: Facts -> Value
checksAnswer facts = object ["checks" .= map checkOf (factsChecks facts)]
  where
    checkOf check =
      object
        [ "id" .= findingId check
        , "rule" .= checkRule check
        , "status" .= statusWord (checkStatus check)
        , "subject" .= checkSubject check
        , "detail" .= checkDetail check
        ]
    statusWord = \case
      Pass -> "pass" :: Text
      Fail -> "fail"
      Unverified -> "unverified"

-- | The paths of a repository that start with the prefix.
filesAnswer :: Sources -> Text -> Text -> Value
filesAnswer sources repo prefix = case sourceFiles sources repo of
  Nothing -> object ["error" .= ("no delivered repository " <> repo)]
  Just paths -> object ["repo" .= repo, "paths" .= [T.pack path | path <- paths, prefix `T.isPrefixOf` T.pack path]]

-- | The first 100 hits of a search, as one data block, with the id that names it.
searchAnswer :: Text -> [Hit] -> Value
searchAnswer ident hits =
  object
    [ "search_id" .= ident
    , "hit_count" .= length hits
    , "hits" .= dataBlock "code" (T.unlines [T.pack (hitPath hit) <> ":" <> T.pack (show (hitLine hit)) <> ": " <> hitText hit | hit <- take 100 hits])
    ]

-- | The versions a registry has, with their publish times.
versionsAnswer :: Text -> Text -> Either Text [Published] -> Value
versionsAnswer eco name history = case history of
  Left why -> object ["error" .= why]
  Right published ->
    object
      [ "ecosystem" .= eco
      , "name" .= name
      , "versions" .= [object ["version" .= publishedVersion p, "published" .= publishedAt p] | p <- take 100 published]
      ]

-- | The releases and tags GitHub lists.
releasesAnswer :: Text -> Either Text [Release] -> Value
releasesAnswer repo history = case history of
  Left why -> object ["error" .= why]
  Right releases ->
    object
      [ "repo" .= repo
      , "releases" .= [object ["tag" .= releaseTag r, "published" .= releaseAt r, "release" .= releaseIsRelease r] | r <- releases]
      ]

-- | A page's text, cut at 20,000 characters, in a data block.
pageAnswer :: Text -> Either Text Text -> Value
pageAnswer url page = case page of
  Left why -> object ["error" .= why]
  Right text -> object ["url" .= url, "text" .= dataBlock "web" (T.take 20000 text)]

-- | A Scan answer as JSON in a data block, or why it could not be read.
scanAnswerOf :: Text -> Either Text Value -> Value
scanAnswerOf path answer = case answer of
  Left why -> object ["error" .= why]
  Right value -> object ["path" .= path, "answer" .= dataBlock "scan" (TE.decodeUtf8Lenient (BL.toStrict (encode value)))]

-- | The log of a run, numbered, at most 400 lines at a time.
runLogAnswer :: Facts -> Sources -> Value -> IO Value
runLogAnswer facts sources input = case find ((== runId) . recordId) (factsRuns facts) of
  Nothing -> pure (object ["error" .= ("no run " <> runId)])
  Just record -> case recordLog record of
    Nothing -> pure (object ["error" .= ("run " <> runId <> " has no log")])
    Just logFile -> do
      content <- sourceLog sources (logName logFile)
      pure $ case content of
        Nothing -> object ["error" .= ("the log of run " <> runId <> " is not there")]
        Just text -> case window input text of
          Left why -> object ["error" .= why]
          Right shown -> object ["run" .= runId, "lines" .= dataBlock "log" shown]
  where
    runId = textField input "run_id"
