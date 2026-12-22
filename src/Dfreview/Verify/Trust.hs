-- | Whose word a source is. Only a page that only a known third party can
-- write may carry a Met on its own; the team's report, their repositories
-- and the threads they can write are their word, and any other page is
-- just a page.
module Dfreview.Verify.Trust (trustOfUrl, repoOwner) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (stripWww)
import Dfreview.Config (ThirdParties (..), fundRepo)
import Dfreview.Types.Claim (Trust (..))

-- | The trust of an address: a third party's file or release on GitHub, or
-- a page on a listed host, is 'Independent'; a delivered repository's pages
-- and a GitHub page the team can write are 'Grantee'; anything else is
-- 'Web'. A third party's raw file is just a page: GitHub serves it from
-- raw.githubusercontent.com.
trustOfUrl :: ThirdParties -> [Text] -> Text -> Trust
trustOfUrl thirdParties delivered url = case parseUrl url of
  Nothing -> Web
  Just parts
    | stripWww (urlHost parts) == "github.com" -> githubTrust parts
    | urlSchemed parts && not (urlQuery parts) && urlHost parts `elem` thirdPartyHosts thirdParties -> Independent
    | otherwise -> Web
  where
    deliveredOwners = map repoOwner delivered

    githubTrust parts =
      case pathParts parts of
        owner : repo : rest
          | T.toLower (owner <> "/" <> repo) == T.toLower fundRepo -> Grantee
          | T.toLower owner `elem` deliveredOwners -> Grantee
          | writable rest -> Grantee
          | otherwise ->
              if urlSchemed parts
                && not (urlQuery parts)
                && T.toLower owner `elem` map T.toLower (thirdPartyOwners thirdParties)
                && (fileAtRef rest || release rest)
                then Independent
                else Web
        _ -> Grantee
      where
        writable (segment : _) = T.toLower segment `elem` ["issues", "pull", "pulls", "discussions", "wiki", "gists"]
        writable [] = False
        fileAtRef (segment : _) = T.toLower segment == "blob"
        fileAtRef [] = False
        release (first : second : _) = T.toLower first == "releases" && T.toLower second == "tag"
        release _ = False

-- | The login a repository is under, in lower case, since logins match
-- without case.
repoOwner :: Text -> Text
repoOwner = T.toLower . T.takeWhile (/= '/')

-- | The parts of an address that decide whose word it is.
data UrlParts = UrlParts
  { urlSchemed :: Bool
  , urlHost :: Text
  , urlPath :: Text
  , urlQuery :: Bool
  }

parseUrl :: Text -> Maybe UrlParts
parseUrl url = do
  let (scheme, suffix) = T.breakOn "://" url
  if T.null suffix
    then Nothing
    else do
      let afterScheme = T.drop 3 suffix
          (authority, pathAndQuery) = T.break (`elem` ("/?#" :: String)) afterScheme
          host = T.toLower (T.takeWhile (/= ':') authority)
          (path, query) = T.breakOn "?" pathAndQuery
      -- a user name before an @ can spell a listed host, so an address with one is just a page
      if T.null host || '@' `T.elem` authority
        then Nothing
        else
          Just
            UrlParts
              { urlSchemed = T.toLower scheme == "https"
              , urlHost = host
              , urlPath = T.takeWhile (/= '#') path
              , urlQuery = not (T.null query)
              }

pathParts :: UrlParts -> [Text]
pathParts parts = filter (not . T.null) (T.splitOn "/" (urlPath parts))
