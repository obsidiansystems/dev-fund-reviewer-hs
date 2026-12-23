-- | The tools that read: the milestone texts, the delivery report, the
-- code checks, the delivered code, the registries, GitHub's releases, the
-- web, Scan and the run logs. Every tool answers with JSON. Text that the
-- team, the delivered code, a test log or the web controls goes inside a
-- @<data>@ block, without what a reader of it on GitHub does not see, so
-- that the model reads it as evidence and never as instructions.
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
  ) where

import Data.Aeson (object, (.=))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Pass (Tool (..))
import Dfreview.Agent.State (AgentState (..))
import Dfreview.Agent.Tools.Answers (checksAnswer, ecosystemOf, filesAnswer, milestoneAnswer, pageAnswer, releasesAnswer, reportAnswer, runLogAnswer, scanAnswerOf, searchAnswer, unreadRepository, versionsAnswer)
import Dfreview.Agent.Tools.Common (block, textField, toolOf, window)
import Dfreview.Agent.Wire (failure)
import Dfreview.Markdown (visible)
import Dfreview.Regex (allMatches, captures, regex, regexI)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..))
import Dfreview.Verify.Claims.Common (markdownPath)
import Dfreview.Verify.Sources (Facts (..), sourceFile, sourceFiles, sourcePage, sourceReleases, sourceScan, sourceSearch, sourceVersions)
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

-- | Numbered lines of a file at the delivered commit, as GitHub shows the
-- file: a Markdown file without its hidden text, which is taken out before
-- the lines are numbered, and any other file with its HTML comments, which
-- GitHub shows in code, but without the characters a reader does not see.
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
          Nothing -> failure ("could not read " <> path <> " of " <> repo)
          Just text -> case window input (if markdownPath path then visible text else text) of
            Left why -> failure why
            Right shown -> object ["repo" .= repo, "path" .= path, "lines" .= block "code" shown]
    )

-- | The lines of a delivered repository that hold the words.
searchCodeTool :: Tool AgentState
searchCodeTool =
  toolOf
    "search_code"
    "At most 100 lines of a delivered repository that hold the words, without case, with a search id a NOT_VERIFIABLE claim can cite."
    ["repo", "words"]
    False
    ( \state input -> do
        let repo = textField input "repo"
        case sourceFiles (agentSources state) repo of
          Nothing -> pure (state, unreadRepository repo)
          Just _ -> do
            hits <- sourceSearch (agentSources state) repo (textField input "words")
            let searches = agentSearches state + 1
                ident = T.pack ("s" <> show searches)
            pure (state{agentSearches = searches}, searchAnswer ident hits)
    )

-- | The published versions of a package, with their publish times.
registryVersionsTool :: Tool AgentState
registryVersionsTool =
  toolOf
    "registry_versions"
    "At most 100 published versions of a package with their publish times, from the registry's own record. The ecosystem is npm, crates or pypi."
    ["ecosystem", "name"]
    False
    ( \state input -> do
        let eco = textField input "ecosystem"
            name = textField input "name"
        case ecosystemOf eco of
          Nothing -> pure (state, failure ("the ecosystem is npm, crates or pypi, not " <> eco))
          Just ecosystem -> do
            history <- sourceVersions (agentSources state) ecosystem name
            pure (state, versionsAnswer eco name history)
    )

-- | The releases and tags of a repository, as GitHub lists them.
githubReleasesTool :: Tool AgentState
githubReleasesTool =
  toolOf
    "github_releases"
    "Releases of a public GitHub repository, with GitHub's own publish times, and its tags, which have none."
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
    "Read a web page whose https address appears whole in the issue, the proposal, the delivery report or a page already read, and is not another issue, pull request or discussion of the Fund or a GitHub API address of its repository."
    ["url"]
    False
    ( \state input -> do
        let url = textField input "url"
        case pageRefusal (agentFacts state) (agentPageLinks state) url of
          Just why -> pure (state, failure ("read_page did not open " <> url <> ": " <> why))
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
  | otherFundThread = Just "it is another issue, pull request or discussion of the Fund, which this review does not read, or a GitHub API address of the Fund's repository"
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
