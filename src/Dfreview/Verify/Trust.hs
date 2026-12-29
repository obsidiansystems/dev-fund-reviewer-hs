-- | Whose word a source is. A page that only tells about the work may carry
-- a Met on its own only when nobody but a known third party can write it;
-- the team's report, their repositories and the threads they can write are
-- their word, and any other page is just a page.
module Dfreview.Verify.Trust (trustOfUrl, repoOwner, FileRef (..), fileRef, holdsRef, nameNow) where

import Data.Aeson (FromJSON, Key, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (hasDotPart, isHash, pathParts, sameRepo, stripWww)
import Dfreview.Config (ThirdParties (..), fundRepo)
import Dfreview.GitHub (ComparisonStatus (..), comparisonStatusPath)
import Dfreview.Http (escapedPart)
import Dfreview.Types.Claim (Trust (..))
import Dfreview.Verify.Sources (Sources (..))

-- | The trust of an address: a third party's file or release on GitHub, or
-- a page on a listed host, is 'Independent'; a delivered repository's pages
-- and raw files and a GitHub page the team can write are 'Grantee'; anything
-- else is 'Web'. A third party's file is its word only at a ref its repository
-- holds, which the address alone cannot show ('fileRef', 'holdsRef'). A
-- third party's raw file is just a page: GitHub serves it from
-- raw.githubusercontent.com.
trustOfUrl :: ThirdParties -> [Text] -> Text -> Trust
trustOfUrl thirdParties delivered url = case parseUrl url of
  Nothing -> Web
  Just parts
    | onGitHub parts -> githubTrust parts
    | urlHost parts == "raw.githubusercontent.com" && githubTrust parts == Grantee -> Grantee
    | urlSchemed parts && not (urlQuery parts) && urlHost parts `elem` thirdPartyHosts thirdParties -> Independent
    | otherwise -> Web
  where
    deliveredOwners = map repoOwner delivered

    githubTrust parts =
      case pathParts (urlPath parts) of
        owner : repo : rest
          | sameRepo (owner <> "/" <> repo) fundRepo -> Grantee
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

-- | The ref a file's address on GitHub names in its repository.
data FileRef
  = -- | A commit of the repository, by its whole hash, which GitHub reads
    -- before any name.
    AtCommit Text Text
  | -- | The repository's default branch, by the name @HEAD@.
    AtHead
  | -- | A branch or a tag of the repository, by one of these names: each
    -- start of the path before the file's own name, since a name can hold
    -- slashes.
    AtName Text [Text]
  | -- | A ref GitHub could read as something else, one in an address with a
    -- character that a repository's name cannot have, or one with no file
    -- after it.
    Unplaced
  deriving stock (Eq, Show)

-- | The ref of a file's address on GitHub, @owner\/name\/blob\/ref\/path@;
-- 'Nothing' for any other address.
fileRef :: Text -> Maybe FileRef
fileRef url = do
  parts <- parseUrl url
  case pathParts (urlPath parts) of
    owner : name : view : rest | onGitHub parts && T.toLower view == "blob" -> Just (refOf owner name rest)
    _ -> Nothing

-- | Where the ref at the start of a file's path is. GitHub reads a ref as
-- git does, for any commit of the repository's fork network, a fork's too,
-- so a ref is placed, as a whole hash or by names, only when nothing in the
-- address can be read as anything else.
refOf :: Text -> Text -> [Text] -> FileRef
refOf owner name rest = case map T.toLower rest of
  first : _ : _
    | hasDotPart parts || not (all plain parts) || any described rest -> Unplaced
    | isHash 40 first -> AtCommit repo first
    -- git gives no branch this name, and GitHub reads it as the default
    -- branch; in small letters it is a name like any other
    | ("HEAD" : _) <- rest -> AtHead
    -- a shorter hash, which git reads from four hex digits on, a pull
    -- request's ref or a full ref name
    | isHash 4 first || first == "pull" || first == "refs" -> Unplaced
    | otherwise -> AtName repo [T.intercalate "/" (take k rest) | k <- [1 .. length rest - 1]]
  _ -> Unplaced
  where
    repo = owner <> "/" <> name
    parts = owner : name : rest
    -- only the characters of a repository's name: a percent sign spells an
    -- escape, which GitHub decodes, and others spell git's revision syntax,
    -- as in "main~1"; a file with any other character in its path, such as a
    -- plus or a letter outside ASCII, is just a page as well
    plain = T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("-_." :: String)))
    -- git reads a name in its describe form, such as "v1.0-2-g3a5b8c1", as
    -- the hash at its end
    described part = "-g" `T.isInfixOf` part && isHash 4 (snd (T.breakOnEnd "-g" part))

-- | Whether GitHub shows that a repository holds a file's ref: its default
-- branch, a branch or a tag of one of its names, or a commit its default
-- branch holds.
holdsRef :: Sources -> FileRef -> IO Bool
holdsRef sources = \case
  AtCommit repo sha -> onDefaultBranch sources repo sha
  AtHead -> pure True
  AtName repo names -> anyHeld repo [space <> name | name <- names, space <- ["heads/", "tags/"]]
  Unplaced -> pure False
  where
    anyHeld _ [] = pure False
    anyHeld repo (ref : refs) = do
      found <- askGitHub sources "ref" ("repos/" <> repo <> "/git/ref/" <> ref)
      -- the answer names the ref GitHub found
      if found == Just ("refs/" <> ref) then pure True else anyHeld repo refs

-- | Whether a repository's default branch holds a commit: compared with the
-- branch, the commit is its head or behind it.
onDefaultBranch :: Sources -> Text -> Text -> IO Bool
onDefaultBranch sources repo sha = askGitHub sources "default_branch" ("repos/" <> repo) >>= maybe (pure False) holds
  where
    holds branch = do
      status <- askGitHub sources "status" (comparisonStatusPath repo (escapedPart branch) sha)
      pure (status == Just Identical || status == Just Behind)

-- | The name a repository has now, when GitHub could be asked: its API
-- answers a repository that moved at its old name.
nameNow :: Sources -> Text -> IO (Maybe Text)
nameNow sources repo = askGitHub sources "full_name" ("repos/" <> repo)

-- | The value of a field in what GitHub's API answers to a path, or
-- 'Nothing' when the answer could not be read or has no such value.
askGitHub :: FromJSON a => Sources -> Key -> Text -> IO (Maybe a)
askGitHub sources field path =
  either (const Nothing) (parseMaybe (withObject "answer" (.: field))) <$> sourceGitHub sources path

-- | The parts of an address that decide whose word it is.
data UrlParts = UrlParts
  { urlSchemed :: Bool
  , urlHost :: Text
  , urlPath :: Text
  , urlQuery :: Bool
  }

-- | Whether an address is on GitHub, with or without @www.@.
onGitHub :: UrlParts -> Bool
onGitHub parts = stripWww (urlHost parts) == "github.com"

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
