-- | Which repositories a delivery report delivers. They are the ones the
-- report links as code, except the Fund's own repository and, in most
-- cases, repositories of the ecosystem's own organizations. Everything
-- here is pure: the caller passes the texts and the links.
module Dfreview.Checks.Repos
  ( -- * Repositories a text links
    reposOf
  , isCodeLink
  , repoOf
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
import Dfreview.Text (lower)

-- | The organizations the ecosystem itself delivers through. A repository
-- of one is upstream code, not the grantee's delivery.
upstreamOwners :: [Text]
upstreamOwners = ["digital-asset", "canton-network", "canton-foundation", "hyperledger-labs", "daml"]

-- | The owners of 'upstreamOwners', for lookup without case.
type Upstreams = [Text]

-- | Whether a link points into a repository's own code (its page, a file
-- or folder, a commit, a release, the tags or a comparison), as against a
-- link to an issue, a pull request or someone's account.
isCodeLink :: Text -> Bool
isCodeLink url = case repoOf url of
  Nothing -> False
  Just _ ->
    let path = githubPath url
     in case T.splitOn "/" path of
          [_owner, _repo] -> True
          (_owner : _repo : view : _) -> view `elem` codeViews
          _ -> False

codeViews :: [Text]
codeViews = ["tree", "blob", "blame", "raw", "commit", "commits", "releases", "tags", "compare", "archive"]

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
    dropHost text
      | "github.com/" `T.isPrefixOf` text = T.drop 11 text
      | "www.github.com/" `T.isPrefixOf` text = T.drop 15 text
      | otherwise = text
    dropScheme text
      | "http://" `T.isPrefixOf` text = T.drop 7 text
      | "https://" `T.isPrefixOf` text = T.drop 8 text
      | otherwise = text
    isName part = not (T.null part) && not (T.any (\c -> c `elem` ("?#%\\ " :: String)) part)
    stripGit r = if ".git" `T.isSuffixOf` r then T.dropEnd 4 r else r

-- | Whether a text is a GitHub address, with or without a scheme.
isGithub :: Text -> Bool
isGithub text =
  "github.com/" `T.isPrefixOf` text
    || "www.github.com/" `T.isPrefixOf` text
    || "https://github.com/" `T.isPrefixOf` text
    || "http://github.com/" `T.isPrefixOf` text

-- | The path of a GitHub address, without its scheme and host, without
-- case for lookup.
githubPath :: Text -> Text
githubPath = lower . T.takeWhile (`notElem` ("?#:" :: String)) . dropHost . dropScheme
  where
    dropScheme text
      | "http://" `T.isPrefixOf` text = T.drop 7 text
      | "https://" `T.isPrefixOf` text = T.drop 8 text
      | otherwise = text
    dropHost text
      | "www.github.com/" `T.isPrefixOf` text = T.drop 15 text
      | "github.com/" `T.isPrefixOf` text = T.drop 11 text
      | otherwise = text

-- | The repositories a text links, as @owner/repo@. Each is listed once,
-- in the spelling of its first mention.
reposOf :: Text -> [Text]
reposOf =
  nubBy (\a b -> lower a == lower b) . mapMaybe repoOf . T.words . T.replace "(" " " . T.replace ")" " "

-- | Whether a repository belongs to an upstream owner, without case.
isUpstream :: Upstreams -> Text -> Bool
isUpstream upstreams repo = case T.splitOn "/" repo of
  (owner : _) -> lower owner `elem` map lower upstreams
  [] -> False

-- | Whether a repository's owner is a grantee's or the grant's: the login
-- without its marks matches, since an organization's legal name holds
-- marks and blanks its login leaves out.
ownerIn :: [Text] -> Text -> Bool
ownerIn logins repo = case T.splitOn "/" repo of
  (owner : _) ->
    let stripped = T.filter (not . \c -> isSpace c || isPunctuation c) (lower owner)
     in stripped `elem` map (T.filter (not . \c -> isSpace c || isPunctuation c) . lower) logins
  [] -> False

-- | Whether a repository is linked by the proposal or the issue body:
-- @owner/repo@ in their words, or the repository named anywhere on a line.
inProposal :: Text -> Text -> Text -> Bool
inProposal proposal issueBody repo =
  repo `elem` mapMaybe repoOf (T.words (unmarked proposal <> " " <> unmarked issueBody))
    || any (\text -> lower repo `T.isInfixOf` lower text) (T.lines proposal <> T.lines issueBody)
  where
    unmarked text = T.replace "(" " " (T.replace ")" " " text)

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
    isFund repo = lower repo == lower fundRepo
    isDelivered repo
      | isUpstream upstreams repo =
          inProposal proposal issueBody repo || ownerIn grantees repo || map lower linked == [lower repo]
      | otherwise = True

-- | The repositories a review reads, at most the limit; the rest are not
-- checked. The first linked are kept, so the report's order decides.
capRepos :: ReadLimits -> [Text] -> [Text]
capRepos limits = take (readReposPerReport limits) . nub
