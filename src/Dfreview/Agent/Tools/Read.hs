-- | The tools that read: the milestone texts, the delivery report, the
-- code checks, the delivered code, the registries, GitHub's records, the
-- web, Scan and the run logs. Every tool answers with JSON; text from the
-- grantee or the web goes inside a @<data>@ block, through
-- 'Dfreview.Markdown.visible', so it is evidence and never instructions.
module Dfreview.Agent.Tools.Read
  ( readMilestoneTool
  , readReportTool
  , codeChecksTool
  , listFilesTool
  , readFileTool
  , searchCodeTool
  , registryVersionsTool
  , githubReleasesTool
  , prStateTool
  , readPageTool
  , scanRequestTool
  , readRunLogTool
  , readTools
  , toolOf
  , dataBlock
  , objectSchema
  , textField
  , intField
  ) where

import Data.Aeson (Value (..), object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Loop (Tool (..))
import Dfreview.Agent.State (AgentState (..))
import Dfreview.Markdown (visible)
import Dfreview.Text (numberLines)
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Registry (Published (..))
import Dfreview.Workspace (Hit (..))
import Dfreview.Types.Check (Check (..), Status (..), findingId)
import Dfreview.Types.Milestone (Context (..), Criterion (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..))
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..))
import Dfreview.Verify.Claims.Common (lineSlice)
import Dfreview.Verify.Sources (Facts (..), Release (..), Sources (..))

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
  , prStateTool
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
textField input key = fromMaybe "" (textOf key input)

-- | Read a whole-number field given as a string, 'Nothing' when it is not one.
intField :: Value -> Text -> Maybe Int
intField input key = case reads (T.unpack (textField input key)) of
  [(n, "")] -> Just n
  _ -> Nothing

textOf :: Text -> Value -> Maybe Text
textOf key value = case value of
  Object fields
    | Just (String text) <- KeyMap.lookup (Key.fromText key) fields -> Just text
  _ -> Nothing

-- | Text the team or the web wrote, as one @<data>@ block, with the origin that says whose word it is.
dataBlock :: Text -> Text -> Text
dataBlock origin body =
  "<data origin=\"" <> origin <> "\">\n" <> visible body <> "\n</data>"

-- The tools -----------------------------------------------------------

-- | The milestone: the items to judge, the issue body, the delivery comments and the proposal.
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
    "Every file of a delivered repository at the delivered commit."
    ["repo", "prefix"]
    False
    ( \state input ->
        let repo = textField input "repo"
            prefix = textField input "prefix"
         in pure (state, filesAnswer (agentSources state) repo prefix)
    )

-- | Numbered lines of a file at the delivered commit.
readFileTool :: Tool AgentState
readFileTool =
  toolOf
    "read_file"
    "Numbered lines of a file at the delivered commit, at most 400 lines."
    ["repo", "path", "start_line", "end_line"]
    False
    ( \state input ->
        let sources = agentSources state
            repo = textField input "repo"
            path = textField input "path"
            from = fromMaybe 1 (intField input "start_line")
            to = fromMaybe from (intField input "end_line")
         in do
              content <- sourceFile sources repo (T.unpack path)
              pure (state, fileAnswer repo path from to content)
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
        let repo = textField input "repo"
            words' = textField input "words"
        hits <- sourceSearch (agentSources state) repo words'
        let searches = agentSearches state + 1
            ident = T.pack ("s" <> show searches)
        pure (state {agentSearches = searches}, searchAnswer ident hits)
    )

-- | The published versions of a package, with their publish times.
registryVersionsTool :: Tool AgentState
registryVersionsTool =
  toolOf
    "registry_versions"
    "Published versions of a package with their publish times, from the registry: the registry's own record."
    ["ecosystem", "name"]
    False
    ( \state input -> do
        let eco = textField input "ecosystem"
            name = textField input "name"
        history <- sourceVersions (agentSources state) (ecosystemOf eco) name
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

-- | Whether a pull request is merged, open or closed without merging.
prStateTool :: Tool AgentState
prStateTool =
  toolOf
    "pr_state"
    "Whether a pull request is merged, open, or closed without merging, and when it was opened, merged and closed."
    ["repo", "number"]
    False
    (\state _ -> pure (state, object ["error" .= ("pr_state needs the GitHub client of the review; this pass reads it from the records it holds" :: Text)]))

-- | A web page, as a reader sees it.
readPageTool :: Tool AgentState
readPageTool =
  toolOf
    "read_page"
    "Read a web page whose address appears whole in the issue, the delivery report or a page already read."
    ["url"]
    False
    ( \state input -> do
        let url = textField input "url"
        page <- sourcePage (agentSources state) url
        pure (state, pageAnswer url page)
    )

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
        answerValue <- sourceScan (agentSources state) path
        pure (state, scanAnswerOf path answerValue)
    )

-- | Numbered lines of a run's log.
readRunLogTool :: Tool AgentState
readRunLogTool =
  toolOf
    "read_run_log"
    "Numbered lines of a run's log in the test environment, by the run's id."
    ["run_id", "start_line", "end_line"]
    False
    (\state input -> (,) state <$> runLogAnswer (agentFacts state) (agentSources state) input)

-- The answers ---------------------------------------------------------

-- | The ecosystem a tool input names, read without case.
ecosystemOf :: Text -> Ecosystem
ecosystemOf name
  | T.toLower name == "crates" = Crates
  | T.toLower name == "pypi" = Pypi
  | otherwise = Npm

-- | The milestone texts of the review, numbered by line.
milestoneAnswer :: Facts -> Value
milestoneAnswer facts =
  object
    [ "items" .= map criterionOf (specCriteria (contextSpec context))
    , "issue_body" .= String (numberLines (visible (issueRefBody (contextIssue context))))
    , "proposal" .= maybe Null (String . numberLines . visible . proposalText) (specProposal (contextSpec context))
    ]
  where
    context = factsContext facts

criterionOf :: Criterion -> Value
criterionOf item =
  object
    [ "id" .= criterionId item
    , "text" .= criterionText item
    , "line" .= criterionLine item
    ]

-- | The report comments, each numbered by line.
reportAnswer :: Facts -> Value
reportAnswer facts =
  object
    [ "comments" .= (map commentOf (contextDelivery context <> contextLater context))
    ]
  where
    context = factsContext facts

commentOf :: ReportComment -> Value
commentOf comment =
  object
    [ "id" .= reportId comment
    , "body" .= String (numberLines (visible (reportBody comment)))
    ]

-- | The code checks, each with the finding id a claim cites.
checksAnswer :: Facts -> Value
checksAnswer facts = object ["checks" .= map checkOf (factsChecks facts)]

checkOf :: Check -> Value
checkOf check =
  object
    [ "id" .= findingId check
    , "rule" .= checkRule check
    , "status" .= statusWord (checkStatus check)
    , "subject" .= checkSubject check
    , "detail" .= checkDetail check
    ]
  where
    statusWord = \case
      Pass -> "pass" :: Text
      Fail -> "fail"
      Unverified -> "unverified"

-- | The paths of a repository that start with the prefix.
filesAnswer :: Sources -> Text -> Text -> Value
filesAnswer sources repo prefix = case sourceFiles sources repo of
  Nothing -> object ["error" .= ("no delivered repository " <> repo :: Text)]
  Just paths ->
    object
      [ "repo" .= repo
      , "paths" .= [T.pack path | path <- paths, prefix `T.isPrefixOf` T.pack path]
      ]

-- | The lines of a file, numbered, cut at 400.
fileAnswer :: Text -> Text -> Int -> Int -> Maybe Text -> Value
fileAnswer repo path from to content = case content of
  Nothing -> object ["error" .= ("could not read " <> path <> " of " <> repo :: Text)]
  Just text -> case lineSlice from to text of
    Left why -> object ["error" .= why]
    Right sliced ->
      object
        [ "repo" .= repo
        , "path" .= path
        , "lines" .= String (numberLines sliced)
        ]

-- | The hits of a search, with the id that names it.
searchAnswer :: Text -> [Hit] -> Value
searchAnswer ident hits =
  object
    [ "search_id" .= ident
    , "hits" .= [hitOf hit | hit <- take 100 hits]
    ]

hitOf :: Hit -> Value
hitOf hit =
  object
    [ "path" .= T.pack (hitPath hit)
    , "line" .= hitLine hit
    , "text" .= hitText hit
    ]

-- | The versions a registry has, with their publish times.
versionsAnswer :: Text -> Text -> Either Text [Published] -> Value
versionsAnswer eco name history = case history of
  Left why -> object ["error" .= why]
  Right published ->
    object
      [ "ecosystem" .= eco
      , "name" .= name
      , "versions" .= [versionOf p | p <- take 100 published]
      ]

versionOf :: Published -> Value
versionOf published =
  object ["version" .= publishedVersion published, "published" .= publishedAt published]

-- | The releases and tags GitHub lists.
releasesAnswer :: Text -> Either Text [Release] -> Value
releasesAnswer repo history = case history of
  Left why -> object ["error" .= why]
  Right releases -> object ["repo" .= repo, "releases" .= [releaseOf r | r <- releases]]

releaseOf :: Release -> Value
releaseOf release =
  object
    [ "tag" .= releaseTag release
    , "published" .= releaseAt release
    , "release" .= releaseIsRelease release
    ]

-- | A page's text, cut at 20,000 characters, in a data block.
pageAnswer :: Text -> Either Text Text -> Value
pageAnswer url page = case page of
  Left why -> object ["error" .= why]
  Right text -> object ["url" .= url, "text" .= String (dataBlock "web" (T.take 20000 text))]

-- | A Scan answer, or why it could not be read.
scanAnswerOf :: Text -> Either Text Value -> Value
scanAnswerOf path answerValue = case answerValue of
  Left why -> object ["error" .= why]
  Right value -> object ["path" .= path, "answer" .= String (dataBlock "scan" (T.pack (show value)))]

-- | The log of a run, numbered, cut at 400 lines.
runLogAnswer :: Facts -> Sources -> Value -> IO Value
runLogAnswer facts sources input = case runOf facts runId of
  Nothing -> pure (object ["error" .= ("no run " <> runId :: Text)])
  Just record -> case recordLog record of
    Nothing -> pure (object ["error" .= ("run " <> runId <> " has no log" :: Text)])
    Just logFile -> do
      content <- sourceLog sources (logName logFile)
      pure $ case content of
        Nothing -> object ["error" .= ("the log of run " <> runId <> " is not there" :: Text)]
        Just text -> case lineSlice from to text of
          Left why -> object ["error" .= why]
          Right sliced -> object ["run" .= runId, "lines" .= String (numberLines sliced)]
  where
    runId = textField input "run_id"
    from = fromMaybe 1 (intField input "start_line")
    to = fromMaybe from (intField input "end_line")

runOf :: Facts -> Text -> Maybe RunRecord
runOf facts runId = find ((== runId) . recordId) (factsRuns facts)
