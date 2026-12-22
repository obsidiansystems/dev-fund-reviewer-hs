-- | Which repositories a delivery report delivers. They are the ones the
-- report links as code, except the Fund's own repository and, in most
-- cases, repositories of the ecosystem's own organizations. Everything
-- here is pure: the caller passes the texts and the links.
module Dfreview.Checks.Repos
  ( -- * Repositories a text links
    reposOf
  , isCodeLink
  , repoOf
  , sameRepo
  , githubPath
  , Upstreams
  , upstreamOwners

    -- * Which are the delivered ones
  , deliveredRepos
  , capRepos
  ) where

import Data.Char (isPunctuation, isSpace)
import Data.List (nub, nubBy)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Config.Limits (ReadLimits (..), readReposPerReport)

-- | The organizations the ecosystem itself delivers through. A repository
-- of one is upstream code, not the grantee's delivery.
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
  Just _ -> case T.splitOn "/" (githubPath url) of
    [_owner, _repo] -> True
    (_owner : _repo : view : _) -> view `elem` codeViews
    _ -> False

dropScheme :: Text -> Text
dropScheme text
  | "http://" `T.isPrefixOf` text = T.drop 7 text
  | "https://" `T.isPrefixOf` text = T.drop 8 text
  | otherwise = text

dropHost :: Text -> Text
dropHost text
  | "www.github.com/" `T.isPrefixOf` text = T.drop 15 text
  | "github.com/" `T.isPrefixOf` text = T.drop 11 text
  | otherwise = text

-- | The @owner/repo@ of a GitHub address, or 'Nothing' for any other text.
--
-- A link may end the repository's name with @.git@, which is not part of
-- the name. A full stop after the address ends the sentence and is not
-- part of the name either.
repoOf :: Text -> Maybe Text
repoOf url
  | not (isGithub url) = Nothing
  | otherwise =
      case T.splitOn "/" (hostless (T.dropWhileEnd (== '.') url)) of
        (owner : repo : _)
          | isName owner && isName repo -> Just (owner <> "/" <> stripGit repo)
        _ -> Nothing
  where
    hostless text = T.dropWhile (== '/') (dropHost (dropScheme text))
    isName part = not (T.null part) && not (T.any (\c -> c `elem` ("?#%\\ " :: String)) part)
    stripGit r = if ".git" `T.isSuffixOf` r then T.dropEnd 4 r else r

-- | Whether a text is a GitHub address, with or without a scheme.
isGithub :: Text -> Bool
isGithub text =
  "github.com/" `T.isPrefixOf` text
    || "www.github.com/" `T.isPrefixOf` text
    || "https://github.com/" `T.isPrefixOf` text
    || "http://github.com/" `T.isPrefixOf` text

-- | Whether two @owner/repo@ names are the same repository, without case.
sameRepo :: Text -> Text -> Bool
sameRepo a b = T.toLower a == T.toLower b

-- | The path of a GitHub address, without its scheme and host, without
-- case for lookup.
githubPath :: Text -> Text
githubPath = T.toLower . T.takeWhile (`notElem` ("?#:" :: String)) . dropHost . dropScheme

-- | Replace parentheses with spaces so that Markdown link syntax
-- (@[label](url)@) does not attach the closing @)@ to the URL when the
-- text is split into words.
unmarked :: Text -> Text
unmarked = T.replace "(" " " . T.replace ")" " "

-- | The repositories a text links, as @owner/repo@. Each is listed once,
-- in the spelling of its first mention.
reposOf :: Text -> [Text]
reposOf = nubBy (\a b -> T.toLower a == T.toLower b) . mapMaybe repoOf . T.words . unmarked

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

-- | The delivered repositories of a report, in order of first appearance.
--
--  * Only a link into a repository's code counts ('isCodeLink'). A link to
--    an issue or a pull request of some repository does not make that
--    repository part of the delivery.
--  * The Fund's own repository is never the delivery.
--  * A repository of an upstream organization is the delivery only when
--    the proposal or the issue body also names it, its owner is a grantee,
--    or it is the only repository the report links.
--  * Any other repository is the delivery.
--
-- The caller caps the list with 'capRepos'; this returns all of them.
deliveredRepos
  :: Upstreams
  -> Text
  -- ^ The proposal text (its links say whose code the grant delivers).
  -> Text
  -- ^ The issue body (a grantee who opens the issue writes it).
  -> [Text]
  -- ^ The links of the report.
  -> [Text]
  -- ^ The logins of the grantee set and the grant's champions.
  -> [Text]
deliveredRepos upstreams proposal issueBody reportLinks grantees = filter isDelivered linked
  where
    linked = filter (not . isFund) (reposOf (T.intercalate "\n" (filter isCodeLink reportLinks)))
    isFund repo = T.toLower repo == T.toLower fundRepo
    isDelivered repo
      | isUpstream upstreams repo =
          inProposal proposal issueBody repo || ownerIn grantees repo || map T.toLower linked == [T.toLower repo]
      | otherwise = True

-- | The repositories a review reads, at most the limit; the rest are not
-- checked. The first linked are kept, so the report's order decides.
capRepos :: ReadLimits -> [Text] -> [Text]
capRepos ReadLimits{readReposPerReport} = take readReposPerReport . nub
