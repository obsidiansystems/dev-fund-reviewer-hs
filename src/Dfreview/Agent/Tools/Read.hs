-- | The tools that read: the milestone texts, the delivery report, the
-- code checks, the delivered code and what changed in it ('listChangesTool'),
-- the registries, GitHub's releases, the web, Scan and the run logs. Every
-- tool answers with JSON. Text that the team, another account, the delivered
-- code, a test log or the web controls goes inside a @<data>@ block, without
-- what a reader of it on GitHub does not see, so that the model reads it as
-- evidence and never as instructions.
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
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Pass (Tool (..))
import Dfreview.Agent.State (AgentState (..), addAddresses)
import Dfreview.Agent.Tools.Answers (checksAnswer, ecosystemOf, filesAnswer, linkCap, listCap, milestoneAnswer, pageAnswer, pageCap, releasesAnswer, reportAnswer, runLogAnswer, scanAnswerOf, searchAnswer, unreadRepository, versionsAnswer)
import Dfreview.Agent.Tools.Changes (listChangesTool)
import Dfreview.Agent.Tools.Common (block, intField, textField, toolOf, window)
import Dfreview.Agent.Wire (failure)
import Dfreview.Checks.Report (othersCap)
import Dfreview.Checks.Url (afterHost, decodeSegment, hasDotPart, pathParts, repoOf, sameRepo, shortPullOf, shortPulls)
import Dfreview.Config (fundRepo)
import Dfreview.Markdown (visible, withoutEndMarks)
import Dfreview.Page (Page (..))
import Dfreview.Regex (Regex, allMatches, regex)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..))
import Dfreview.Verify.Claims.Common (shownSource, targetOf)
import Dfreview.Verify.Sources (Facts (..), otherFundPage, sourceFiles, sourcePage, sourceReleases, sourceScan, sourceSearch, sourceVersions)
import Dfreview.Workspace (searchCap, skipFolders)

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
  , listChangesTool
  , readPageTool
  , scanRequestTool
  , readRunLogTool
  ]

-- The tools -----------------------------------------------------------

-- | The milestone: the items to judge, the issue body, the proposal and the
-- day on which it was merged.
readMilestoneTool :: Tool AgentState
readMilestoneTool =
  toolOf
    "read_milestone"
    "The milestone items to judge, the issue body and the proposal, each line numbered, so that a claim can cite them, and the day on which the proposal was merged."
    []
    False
    (\state _ -> pure (state, milestoneAnswer (agentFacts state)))

-- | The delivery report and the grantee's later comments, and the comments
-- that the grantee and other accounts posted before the report, numbered by
-- line.
readReportTool :: Tool AgentState
readReportTool =
  toolOf
    "read_report"
    ("The delivery report with line numbers: the report comments and the grantee's later comments, and under earlier the other comments that the grantee posted before the report, so a REPORT_TEXT claim can cite them. Where an earlier comment and the report differ, the report holds. Under others, the comments that other accounts posted on the issue before the report, so a COMMENT_TEXT claim can cite them. When these have more than " <> T.pack (show othersCap) <> " characters together, each is cut at an equal share.")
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
-- file ('shownSource'). The addresses in the file may be opened next.
readFileTool :: Tool AgentState
readFileTool =
  toolOf
    "read_file"
    "Numbered lines of a file at the delivered commit: at most 400 lines, both ends included. Leave end_line empty to read 400 lines from start_line. Of a PDF, such as an audit report, they are the lines of its text, without what its pictures show."
    ["repo", "path", "start_line", "end_line"]
    False
    ( \state input -> do
        let repo = textField input "repo"
            path = textField input "path"
        content <- shownSource (agentSources state) repo (T.unpack path)
        pure $ case content of
          Left why -> (state, failure ("could not read " <> path <> " of " <> repo <> ": " <> why))
          Right text -> (,) (addAddresses (addressesIn text) state) $ case window input text of
            Left why -> failure why
            Right shown -> object ["repo" .= repo, "path" .= path, "lines" .= block "code" shown]
    )

-- | The lines of a delivered repository that hold the words.
searchCodeTool :: Tool AgentState
searchCodeTool =
  toolOf
    "search_code"
    ("At most " <> T.pack (show listCap) <> " lines of a delivered repository that hold the words, without case, with a search id a NOT_VERIFIABLE claim can cite. hit_count says how many there are, and a search stops at " <> T.pack (show searchCap) <> ". PDF files and files in folders named " <> sentenceList (map T.pack skipFolders) <> " are not searched.")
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
    ("At most " <> T.pack (show listCap) <> " published versions of a package with their publish times, newest first, from the registry's own record. version_count says how many there are. The ecosystem is npm, crates or pypi.")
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
    ("Read any page or raw file of a repository on GitHub, delivered or not, such as the page of a folder, a commit or a pull request. The exceptions are the Fund's repository, and this bot's own when it is not the delivery. A page there or on another site opens only when its https address appears whole in " <> addressPlaces <> ". It opens no page that can show another issue, pull request or discussion of the Fund, such as a list of them, and of GitHub's API only an address that names another repository. At most " <> T.pack (show pageCap) <> " characters are shown at once: part says which part of how many an answer holds, when the page has more than one. Leave part empty for the first, or give the number of another. Read the page to its end before you say that something is not on it. With the first part, links lists the first " <> T.pack (show linkCap) <> " https addresses to which the page links, which can be read next. Of a page on GitHub it leaves out those to github.com. The page of a pull request starts with the files that it changes, and its address with .diff after it gives the changes themselves. The page of a comparison of two versions starts with its files and commits. Of a PDF, such as an audit report, the words of its pages are shown, and nothing of its pictures. Of a video on YouTube the title, the channel, the day and the description are shown, where YouTube gives them, and nothing of what is said or shown in it. Of a post on X the words, the author and the day are shown, where X gives them, and never its pictures or the replies to it.")
    ["url", "part"]
    False
    ( \state input -> do
        let url = textField input "url"
        case pageRefusal (agentFacts state) (agentAddresses state) url of
          Just why -> pure (state, failure ("read_page did not open " <> url <> ": " <> why))
          Nothing -> do
            page <- fmap withOwnLinks <$> sourcePage (agentSources state) url
            let given = either (const []) (\found -> addressesIn (pageText found) <> pageLinks found) page
            pure (addAddresses given state, pageAnswer url (fromMaybe 1 (intField input "part")) page)
    )

-- | A page with the links that the model may open next. Each is an address
-- and nothing more, since the bot's comment prints that of a page that a
-- claim quotes. Of a page on GitHub the links to GitHub are left out, since
-- most of them are GitHub's own.
withOwnLinks :: Page -> Page
withOwnLinks page = page{pageLinks = filter isOwn (pageLinks page)}
  where
    isOwn link = wholeAddress link && not (onGitHub (pageAddress page) && onGitHub link)
    onGitHub = isJust . afterHost

-- | Why the model may not open an address, or 'Nothing' when it may. The
-- address must be https. It must be that of a page or a raw file of a
-- repository on GitHub, so that the model can look wherever an item would
-- stand, such as in Canton's own repositories, or appear whole in what a
-- reader of the milestone sees (the issue, the proposal, the delivery
-- report, the grantee's other comments and those of other accounts before
-- the report), in a delivered file already read, or in the text or the links
-- of a page already read. So an address that the model makes up leads to
-- GitHub, and never to a server that the team or another account can watch.
-- A page that can show another issue, pull request or discussion of the Fund
-- is never opened: that is another milestone or proposal, and in a
-- measurement it could show how that milestone was judged. So could the
-- other pages of the Fund's repository and those of the bot's own, which
-- therefore need their address in one of these places. When the bot's
-- repository is the delivery, its pages open like any other's.
pageRefusal :: Facts -> Set Text -> Text -> Maybe Text
pageRefusal facts seen url
  | not ("https://" `T.isPrefixOf` url) = Just "it opens https addresses only"
  | Just why <- otherFundPage facts url = Just why
  | not (ownPage || Set.member url given) =
      Just ("it is no page of a repository on GitHub other than the Fund's and this bot's, or its address holds a step up or an unescaped bracket, quotation mark or blank, and the address does not appear whole in " <> addressPlaces)
  | otherwise = Nothing
  where
    context = factsContext facts
    given = seen <> Set.fromList (concatMap addressesIn milestoneTexts)
    milestoneTexts =
      issueRefBody (contextIssue context)
        : maybe [] (\p -> [proposalText p]) (specProposal (contextSpec context))
          <> map reportBody (contextDelivery context <> contextLater context <> contextEarlier context <> contextOthers context)
    -- the bot's comment prints the address of a page that a claim quotes, so
    -- one that the model makes up is an address and nothing more; a step up
    -- the path, also an escaped one, could lead out of the repository
    ownPage =
      maybe False opens repository
        && wholeAddress url
        && not (hasDotPart (pathParts (T.replace "%2e" "." (decodeSegment (T.toLower url)))))
    -- GitHub serves a repository's raw files from a host of their own
    repository = repoOf (T.replace "https://raw.githubusercontent.com/" "https://github.com/" url)
    -- of the Fund's repository only the pages of a named thread open
    opens repo
      | sameRepo repo fundRepo = maybe False (`elem` mapMaybe shortPullOf (Set.toList given)) (shortPullOf url)
      | any (sameRepo repo) botRepos = isJust (targetOf facts repo)
      | otherwise = True

-- | The bot's own repositories: the one that the Fund's workflows take it
-- from, and the one where it was written. Their folder @eval@ says how past
-- milestones were judged.
botRepos :: [Text]
botRepos = ["canton-foundation/dev-fund-reviewer", "obsidiansystems/dev-fund-reviewer-hs"]

-- | The places where 'pageRefusal' looks for an address, as the description of
-- @read_page@ and the refusal name them.
addressPlaces :: Text
addressPlaces = "the issue, the proposal, the delivery report, a comment before it, a delivered file already read, or the text or the links of a page already read"

-- | The https addresses a text holds, each whole: up to white space or a
-- character that cannot end an address, without a closing full stop,
-- comma or mark of emphasis that belongs to the sentence. A pull request or
-- an issue written short, as @acme/widget#7@, counts with the address to
-- which GitHub links it.
addressesIn :: Text -> [Text]
addressesIn text =
  map withoutEndMarks (allMatches addressPattern shown)
    <> map (("https://github.com/" <>) . T.replace "#" "/issues/") (shortPulls shown)
  where
    shown = visible text

-- | An https address, up to white space or a character that cannot end one.
addressPattern :: Regex
addressPattern = regex "https://[^\\s<>\"'`()\\[\\]{}|\\\\^]+"

-- | Whether a text is one address and nothing more. It may end in a mark that
-- could end a sentence, as the address of a folder @__tests__@ does.
wholeAddress :: Text -> Bool
wholeAddress url = addressesIn url == [withoutEndMarks url]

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
    "Numbered lines of a run's log in the test environment, by the run's id: at most 400 lines, both ends included. Leave end_line empty to read 400 lines from start_line."
    ["run_id", "start_line", "end_line"]
    False
    (\state input -> (,) state <$> runLogAnswer (agentFacts state) (agentSources state) input)
