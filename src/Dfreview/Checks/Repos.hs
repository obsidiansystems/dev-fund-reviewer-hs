-- | Which repositories a delivery report delivers: of those it links as
-- code, or else by their sites on GitHub Pages, the ones that something ties
-- to the grant ('deliveredRepos'), except the Fund's own repository and, in
-- most cases, repositories of the ecosystem's own organizations. Everything
-- here is pure: the caller passes the proposal, the issue and the links.
module Dfreview.Checks.Repos
  ( -- * Repositories a text links
    reposOf
  , isCodeLink
  , codeRepos
  , sameRepo
  , githubPath
  , Upstreams
  , upstreamOwners
  , isUpstream

    -- * Which are the delivered ones
  , deliveredRepos
  , capRepos
  ) where

import Data.Char (isPunctuation, isSpace)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Delivered (pathCitations)
import Dfreview.Checks.Url (afterHost, linksInto, pagesRepo, pathParts, repoOf, sameRepo)
import Dfreview.Config (fundRepo)
import Dfreview.Config.Limits (ReadLimits (..), readReposPerReport)
import Dfreview.Markdown (codeSpans, linkUrl, links)
import Dfreview.People.Org (sameOrg)
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.Spec.Reference (sameTitle)
import Dfreview.Types.Milestone (IssueRef (..), Proposal (..), Spec (..))
import Dfreview.Verify.Trust (repoOwner)

-- | The organizations the ecosystem itself delivers through. A repository
-- of one is upstream code, in most reports not the grantee's delivery.
upstreamOwners :: [Text]
upstreamOwners = ["digital-asset", "canton-network", "canton-foundation", "hyperledger-labs", "daml"]

-- | The owners of 'upstreamOwners', for lookup without case.
type Upstreams = [Text]

-- | Path segments that mean a GitHub link targets the repository's own
-- code, as against an issue, a pull request, or someone's account.
codeViews :: [Text]
codeViews = ["tree", "blob", "blame", "raw", "commit", "commits", "releases", "tags", "compare", "archive"]

-- | Whether a link points into a repository's own code (its page, a file
-- or folder, a commit, a release, the tags or a comparison), as against a
-- link to an issue, a pull request or someone's account.
isCodeLink :: Text -> Bool
isCodeLink url = case repoOf url of
  Nothing -> False
  Just _ -> case pathParts (githubPath url) of
    [_owner, _repo] -> True
    (_owner : _repo : view : _) -> view `elem` codeViews
    _ -> False

-- | The repositories a report links as code, in order of first appearance,
-- never the Fund's own.
codeRepos :: [Text] -> [Text]
codeRepos reportLinks = filter (not . sameRepo fundRepo) (reposOf (T.intercalate "\n" (filter isCodeLink reportLinks)))

-- | The path of a GitHub address, without its scheme and host, without
-- case for lookup.
githubPath :: Text -> Text
githubPath = T.toLower . T.takeWhile (`notElem` ("?#:" :: String)) . fromMaybe "" . afterHost

-- | Replace parentheses with spaces so that Markdown link syntax
-- (@[label](url)@) does not attach the closing @)@ to the URL when the
-- text is split into words.
unmarked :: Text -> Text
unmarked = T.replace "(" " " . T.replace ")" " "

-- | The repositories a text links, as @owner/repo@. Each is listed once,
-- in the spelling of its first mention.
reposOf :: Text -> [Text]
reposOf = nubOrdOn T.toLower . mapMaybe repoOf . T.words . unmarked

-- | Whether a repository belongs to an upstream owner, without case.
isUpstream :: Upstreams -> Text -> Bool
isUpstream upstreams repo = case T.splitOn "/" repo of
  (owner : _) -> T.toLower owner `elem` map T.toLower upstreams
  [] -> False

-- | Strip punctuation and whitespace for fuzzy comparison: an
-- organization's legal name (@Acme, Inc.@) matches its login (@acmeinc@).
stripMarks :: Text -> Text
stripMarks = T.filter (\c -> not (isSpace c || isPunctuation c)) . T.toLower

-- | Whether a repository's owner is a grantee's or the grant's: the login
-- without its marks matches, since an organization's legal name holds
-- marks and blanks its login leaves out.
ownerIn :: [Text] -> Text -> Bool
ownerIn logins repo = case T.splitOn "/" repo of
  (owner : _) -> stripMarks owner `elem` map stripMarks logins
  [] -> False

-- | Whether a repository is linked by the proposal or the issue body:
-- @owner/repo@ in their words, or the repository named anywhere on a line.
inProposal :: Text -> Text -> Text -> Bool
inProposal proposal issueBody repo =
  repo `elem` mapMaybe repoOf (T.words (unmarked proposal <> " " <> unmarked issueBody))
    || any (\text -> T.toLower repo `T.isInfixOf` T.toLower text) (T.lines proposal <> T.lines issueBody)

-- | The owners of the repositories a proposal links, or names in a code
-- span by the address or as @owner/repo@. The scope of a package, as in
-- @@acme/sdk@, is no owner.
proposalOwners :: Text -> [Text]
proposalOwners proposal = map (T.takeWhile (/= '/')) (reposOf addresses <> filter isRepo spans)
  where
    addresses = T.unwords (proposal : map linkUrl (links proposal) <> spans)
    spans = map snd (codeSpans proposal)
    isRepo named = not ("@" `T.isPrefixOf` named) && repoOf ("github.com/" <> named) == Just named

-- | Whether a link fixes a version of its repository, as the links that
-- the delivered commit is read from do ('pathCitations'): a release or one
-- of its files, a commit, or a file or folder at a commit or a version. A
-- branch, such as @tree/main@, fixes none.
pinsVersion :: Text -> Bool
pinsVersion = not . null . pathCitations . githubPath

-- | Whether a link points at a file or a folder of its repository, a
-- file's raw and blame views included.
linksFile :: Text -> Bool
linksFile = matches fileView . githubPath

fileView :: Regex
fileView = regex "^[^/]+/[^/]+/(?:blob|tree|raw|blame)/"

-- | Whether links into a repository only quote it: they give one address in
-- its code, and that one names lines of a file, as a report quotes another
-- project's code.
quotesOnly :: [Text] -> Bool
quotesOnly intoRepo = case nubOrd (filter isCodeLink intoRepo) of
  [link] -> matches linesOfFile link
  _ -> False

-- | What stands in an address that names lines of a file, as in @#L10-L20@.
linesOfFile :: Regex
linesOfFile = regex "#L\\d"

-- | Whether a title names a repository by its own name, read as titles are
-- compared ('sameTitle'): @Acme DevKit@ names @acme-labs/acme-devkit@. Only
-- a name whose words a hyphen or an underscore joins counts, since a title
-- can hold a single word, such as wallet or sdk, without meaning the
-- repository.
namedIn :: Text -> Text -> Bool
namedIn title repo = T.any (\c -> c == '-' || c == '_') name && sameTitle (Just name) (Just title)
  where
    name = T.takeWhileEnd (/= '/') repo

-- | The delivered repositories of a report, in order of first appearance.
--
--  * Only a link into a repository's code counts ('isCodeLink'). A link to
--    an issue or a pull request of some repository does not make that
--    repository part of the delivery.
--  * The Fund's own repository is never the delivery.
--  * A repository of an upstream organization is the delivery only when
--    the proposal or the issue body also names it, its owner is a grantee,
--    or it is the only repository the report links. When the grant is an
--    upstream organization's own, one whose files the report links or that
--    it pins to a version is the delivery too, unless the report also links
--    a repository outside those organizations.
--  * Any other repository is the delivery only when its owner is a grantee
--    or the grant's organization, or owns a repository the proposal links or
--    names in a code span, when the report pins it to a version
--    ('pinsVersion'), or when it is the only one outside the upstream
--    organizations that the report links and the report links files of it or
--    the issue's title names it ('namedIn'). A link to its page alone is not
--    enough: a report also links other parties' code as its evidence, and
--    the proposal's text names such code too, so only the title's words
--    count.
--  * A report that links a repository's code once, by lines of a file
--    ('quotesOnly'), quotes it. That repository then counts as not linked,
--    unless the proposal or the issue names it, or its owner makes it the
--    delivery or is the grant's organization.
--  * When no linked repository is the delivery, a link to a site on GitHub
--    Pages stands for the repository that publishes it ('pagesRepo'), when
--    the owner or the issue's title ties that one to the grant in the same
--    way. A site of an upstream organization does not.
--
-- The caller caps the list with 'capRepos'; this returns all of them.
deliveredRepos
  :: Upstreams
  -> Spec
  -- ^ The proposal (its organization and the repositories it names say whose code the grant delivers).
  -> IssueRef
  -- ^ The issue (its title names the grant, and a grantee who opens it writes its body).
  -> [Text]
  -- ^ The links of the report.
  -> [Text]
  -- ^ The logins of the grantee set.
  -> [Text]
deliveredRepos upstreams spec issue reportLinks grantees = case filter isDelivered linked of
  [] -> filter (\repo -> owned repo || named repo) published
  delivered -> delivered
  where
    linked = filter (not . isQuoted) (codeRepos reportLinks)
    upstream = isUpstream upstreams
    published = filter (not . upstream) (nubOrdOn T.toLower (mapMaybe pagesRepo reportLinks))
    named = namedIn (issueRefTitle issue)
    outsideUpstream = filter (not . upstream) linked
    proposal = maybe "" proposalText (specProposal spec)
    proposed = inProposal proposal (issueRefBody issue)
    owners = grantees <> proposalOwners proposal
    -- whether the owner alone makes a repository the delivery
    owned repo
      | upstream repo = ownerIn grantees repo
      | otherwise = ownerIn owners repo || ofGrant (repoOwner repo)
    ofGrant login = maybe False (sameOrg login) (specOrganization spec)
    upstreamGrant = any ofGrant upstreams
    isQuoted repo =
      quotesOnly (linksInto repo reportLinks)
        && not (proposed repo || named repo || owned repo || ofGrant (repoOwner repo))
    isDelivered repo
      | upstream repo =
          proposed repo
            || owned repo
            || linked == [repo]
            || (upstreamGrant && null outsideUpstream && (filesLinked || pinned))
      | otherwise =
          owned repo
            || pinned
            || (outsideUpstream == [repo] && (filesLinked || named repo))
      where
        intoRepo = linksInto repo reportLinks
        filesLinked = any linksFile intoRepo
        pinned = any pinsVersion intoRepo

-- | The repositories a review reads, at most the limit, and the others,
-- which it does not read. The first linked are read, so the report's order
-- decides.
capRepos :: ReadLimits -> [Text] -> ([Text], [Text])
capRepos ReadLimits{readReposPerReport} = splitAt readReposPerReport . nubOrd
