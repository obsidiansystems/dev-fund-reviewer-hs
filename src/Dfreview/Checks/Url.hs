-- | How a link in a delivery report is read. The classification is pure and
-- knows only what the address says: which host it is on, which kind of page
-- it names, and the parts of it a check needs (a repository, a ref, a path,
-- a number). What exists behind the address is decided by the reader.
module Dfreview.Checks.Url
  ( LinkKind (..)
  , classifyLink
  , decodeSegment
  , linkRepo
  , linkPath
  , needsRefNames
  , splitRef
  , hasDotPart
  , isHash
  , pathParts
  , sectionOf
  , withoutSection
  , normaliseUrl
  , isWeb

    -- * The repository of an address
  , stripWww
  , dropScheme
  , afterHost
  , repoOf
  , stripGit
  , pagesRepo
  , sameRepo
  , linksInto
  , linksRepo

    -- * An address in a text
  , bareUrlPattern
  , shortPulls
  , shortPullOf
  , threadOf
  ) where

import Data.Char (isHexDigit)
import Data.Either (fromRight)
import Data.Foldable (asum)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Regex (Regex, allMatches, matches, regex, regexI)
import Network.HTTP.Types.URI (urlDecode)
import Text.Read (readMaybe)

-- | A web address as it stands in a text, up to the next blank.
bareUrlPattern :: Regex
bareUrlPattern = regexI "https?://\\S+"

-- | The pull requests and the issues that a text names in GitHub's short
-- form, such as @acme/widget#7@.
shortPulls :: Text -> [Text]
shortPulls = allMatches shortPullPattern

-- | A pull request or an issue in GitHub's short form that does not end a
-- longer path or address.
shortPullPattern :: Regex
shortPullPattern = regex "(?<![\\w/.@-])[\\w.-]+/[\\w.-]+#\\d+\\b"

-- | The short form, in lower case, of the pull request or the issue that
-- 'threadOf' gives.
shortPullOf :: Text -> Maybe Text
shortPullOf url = do
  (repo, number) <- threadOf url
  pure (T.toLower repo <> "#" <> T.pack (show number))

-- | How the address of a pull request ends when GitHub answers with its
-- changes as text.
changesEndings :: [Text]
changesEndings = [".diff", ".patch"]

-- | The repository and the number of the pull request or the issue on GitHub
-- whose page an address opens, or whose changes when it ends in one of
-- 'changesEndings'; 'Nothing' for any other address.
threadOf :: Text -> Maybe (Text, Int)
threadOf url = case classifyLink (fromMaybe page (asum (map (`T.stripSuffix` page) changesEndings))) of
  LinkPull repo number -> Just (repo, number)
  LinkIssue repo number -> Just (repo, number)
  _ -> Nothing
  where
    -- without the query too, such as the ?full_index=1 of a pull request's changes
    page = T.takeWhile (/= '?') (withoutSection url)

-- | The kinds of address a delivery report cites, with the parts a check
-- reads from them.
data LinkKind
  = -- | A repository's own page, @owner\/name@.
    LinkRepo Text
  | -- | A file at a ref: repository, ref, path. The ref is the first part
    -- after @blob@; a branch or tag whose name holds a slash takes more
    -- of the path, which only the repository's refs tell ('splitRef').
    LinkBlob Text Text Text
  | -- | A folder (or a repository) at a ref: repository, ref, path (empty
    -- for the root). The ref is read as a file's is.
    LinkTree Text Text Text
  | -- | A commit: repository, hash as written.
    LinkCommit Text Text
  | -- | A release tag: repository, tag. A tag of which no release was
    -- made has the same page, which shows the tag alone.
    LinkRelease Text Text
  | -- | A pull request: repository, number.
    LinkPull Text Int
  | -- | An issue: repository, number.
    LinkIssue Text Int
  | -- | One comment of an issue or pull request: repository, comment id.
    LinkIssueComment Text Int
  | -- | A GitHub Actions run: repository, run id.
    LinkActionRun Text Int
  | -- | GitHub's comparison of two versions: repository, and what the
    -- address gives after @compare@, such as @v1.0.0...v1.1.0@.
    LinkCompare Text Text
  | -- | Another page of a repository on GitHub, such as its wiki or a
    -- discussion: repository.
    LinkPage Text
  | -- | A package page on npm.
    LinkNpm Text
  | -- | A crate page on crates.io.
    LinkCrates Text
  | -- | A project page on PyPI.
    LinkPypi Text
  | -- | Any other address with a scheme.
    LinkWeb
  | -- | An address the checks leave alone, with why.
    LinkSkip Text
  deriving stock (Eq, Show)

-- | The repository a GitHub address is in.
linkRepo :: LinkKind -> Maybe Text
linkRepo = \case
  LinkRepo repo -> Just repo
  LinkBlob repo _ _ -> Just repo
  LinkTree repo _ _ -> Just repo
  LinkCommit repo _ -> Just repo
  LinkRelease repo _ -> Just repo
  LinkPull repo _ -> Just repo
  LinkIssue repo _ -> Just repo
  LinkIssueComment repo _ -> Just repo
  LinkActionRun repo _ -> Just repo
  LinkCompare repo _ -> Just repo
  LinkPage repo -> Just repo
  _ -> Nothing

-- | The path of the file or the folder that a GitHub address shows.
linkPath :: LinkKind -> Maybe Text
linkPath = \case
  LinkBlob _ _ path -> Just path
  LinkTree _ _ path -> Just path
  _ -> Nothing

-- | Whether only the repository's branches and tags tell where a file or
-- folder link's ref ends: the ref may take more than the link's first
-- part, and that part is no full commit hash and not @HEAD@, which git
-- gives no branch as its name and GitHub reads as the default branch. A
-- path with a @.@ or @..@ part is left unread, whatever they are.
needsRefNames :: Bool -> [Text] -> Bool
needsRefNames folder parts = case parts of
  first : _ -> not (hasDotPart parts) && lastRefEnd folder parts > 1 && not (isHash 40 first) && first /= "HEAD"
  [] -> False

-- | The ref and the path of a file or folder link, from its parts after
-- @blob@ or @tree@ and the names of the repository's branches and tags
-- that start with its first part. The ref ends where the one branch or tag
-- the parts name ends, else after a short commit hash; 'Left' says why the
-- link is not read.
splitRef :: Bool -> [Text] -> [Text] -> Either Text (Text, Text)
splitRef folder parts names
  | hasDotPart parts = Left "the link's path has a \".\" or \"..\" part"
  | not (needsRefNames folder parts) = Right (refAt 1)
  | otherwise = case [k | k <- [1 .. lastRefEnd folder parts], fst (refAt k) `elem` names] of
      [k] -> Right (refAt k)
      []
        | any (isHash 7) (take 1 parts) -> Right (refAt 1)
        | otherwise -> Left "the link names no branch, tag or commit of the repository"
      _ -> Left "the bot cannot tell which branch or tag the link names: more than one fits"
  where
    refAt k = (joinPath (take k parts), joinPath (drop k parts))

-- | Whether a path has a @.@ or @..@ part.
hasDotPart :: [Text] -> Bool
hasDotPart = any (\part -> part == "." || part == "..")

-- | The last part of a file or folder link that its ref can take: a file
-- link leaves its file's name to the path.
lastRefEnd :: Bool -> [Text] -> Int
lastRefEnd folder parts = if folder then length parts else max 1 (length parts - 1)

-- | Whether a text is a commit hash of at least so many hexadecimal digits.
isHash :: Int -> Text -> Bool
isHash least text = T.length text >= least && T.length text <= 40 && T.all isHexDigit text

-- | Read an address as one of the kinds above. Only the address is read,
-- never the network.
classifyLink :: Text -> LinkKind
classifyLink raw
  | T.null url = LinkSkip "an empty link"
  | isScheme "mailto:" = LinkSkip "a mailto link"
  | isScheme "tel:" = LinkSkip "a telephone link"
  | "#" `T.isPrefixOf` url = LinkSkip "an anchor into the same page"
  | otherwise = case schemeOf url of
      Nothing -> LinkSkip "a link with no address"
      Just (host, path, fragment) ->
        let segments = map decodeSegment (pathParts path)
         in kindOf (stripWww host) segments fragment
  where
    url = T.strip raw
    isScheme prefix = T.toLower prefix `T.isPrefixOf` T.toLower url

-- | The section of a file that the address of its page names after the
-- @#@, with its percent escapes decoded. What follows @:~:@ there marks
-- words for the browser and names no section.
sectionOf :: Text -> Maybe Text
sectionOf url = case schemeOf url of
  Just (_, _, fragment)
    | let name = fst (T.breakOn ":~:" fragment)
    , not (T.null name || matches noSection name) ->
        Just (percentDecoded name)
  _ -> Nothing

-- | What GitHub writes after the @#@ that is no section of the file: a file
-- as a whole, such as the README or the license, and lines of the file's
-- source.
noSection :: Regex
noSection = regexI "^([\\w.-]+-ov-file|readme|L\\d+(C\\d+)?(-L\\d+(C\\d+)?)?)$"

-- | An address without the section that it names after the @#@. That of one
-- comment then gives the page of the whole pull request.
withoutSection :: Text -> Text
withoutSection = T.takeWhile (/= '#')

-- | The host, the path without its first slash and without the query, and
-- the fragment.
schemeOf :: Text -> Maybe (Text, Text, Text)
schemeOf url =
  let (before, after) = T.breakOn "#" url
      fragment = T.drop 1 after
      rest = T.takeWhile (/= '?') (dropScheme before)
      (host, path) = T.breakOn "/" rest
   in if T.null rest || T.null host
        then Nothing
        else Just (host, T.drop 1 path, fragment)

-- | An address without the @https:\/\/@ or @http:\/\/@ before its host.
dropScheme :: Text -> Text
dropScheme url
  | "https://" `T.isPrefixOf` T.toLower url = T.drop 8 url
  | "http://" `T.isPrefixOf` T.toLower url = T.drop 7 url
  | otherwise = url

-- | The host in lower case, without a leading @www.@.
stripWww :: Text -> Text
stripWww host = fromMaybe lowered (T.stripPrefix "www." lowered)
  where
    lowered = T.toLower host

-- | What follows the host of a GitHub address, or 'Nothing' for any other
-- text. The scheme may be left out and the host may start with @www.@;
-- neither is read with case.
afterHost :: Text -> Maybe Text
afterHost text
  | stripWww host == "github.com" = Just (T.drop 1 rest)
  | otherwise = Nothing
  where
    (host, rest) = T.breakOn "/" (dropScheme text)

-- | The @owner/repo@ of a GitHub address, or 'Nothing' for any other text.
--
-- A link may end the repository's name with @.git@, which is not part of
-- the name. A full stop after the address ends the sentence and is not
-- part of the name either, and nor are a query and a fragment.
repoOf :: Text -> Maybe Text
repoOf url = do
  path <- afterHost url
  case T.splitOn "/" (address path) of
    (owner : repo : _)
      | isName owner && isName repo -> Just (owner <> "/" <> stripGit repo)
    _ -> Nothing
  where
    address = T.dropWhileEnd (== '.') . T.takeWhile (`notElem` ("?#" :: String)) . T.dropWhile (== '/')
    isName part = not (T.null part) && not (T.any (\c -> c `elem` ("%\\ " :: String)) part)

-- | A repository's name without the @.git@ that ends it in a clone address.
stripGit :: Text -> Text
stripGit name = fromMaybe name (T.stripSuffix ".git" name)

-- | The repository that publishes an address on GitHub Pages:
-- @https:\/\/acme.github.io\/sdk\/start@ comes from @acme\/sdk@. The site
-- of an account, @https:\/\/acme.github.io@, names no repository.
pagesRepo :: Text -> Maybe Text
pagesRepo url = do
  owner <- T.stripSuffix ".github.io" (T.toLower host)
  repoOf ("github.com/" <> owner <> path)
  where
    (host, path) = T.breakOn "/" (dropScheme url)

-- | Whether two @owner/repo@ names are the same repository, without case.
sameRepo :: Text -> Text -> Bool
sameRepo a b = T.toLower a == T.toLower b

-- | The links into a repository, its name read without case.
linksInto :: Text -> [Text] -> [Text]
linksInto repo = filter (maybe False (sameRepo repo) . repoOf)

-- | Whether one of these links goes into the repository.
linksRepo :: Text -> [Text] -> Bool
linksRepo repo = not . null . linksInto repo

kindOf :: Text -> [Text] -> Text -> LinkKind
kindOf host segments fragment =
  case host of
    "github.com" -> githubKind segments
    "npmjs.com" -> registryKind LinkNpm "package" segments
    "crates.io" -> registryKind LinkCrates "crates" segments
    "pypi.org" -> registryKind LinkPypi "project" segments
    _ -> LinkWeb
  where
    -- the path GitHub keeps for files attached to comments names no repository
    githubKind ("user-attachments" : _) = LinkSkip "a file attached to a GitHub comment"
    -- neither an owner nor a repository's name holds a slash, so an address
    -- that escapes one there names no repository
    githubKind (owner : name : _)
      | T.any (== '/') (owner <> name) = LinkWeb
    githubKind (owner : name : "issues" : "comments" : idText : _)
      | Just commentId <- readSome idText = LinkIssueComment (owner <> "/" <> name) commentId
    githubKind (owner : name : rest)
      | T.null owner || T.null name = LinkSkip "a GitHub address with no repository"
      | otherwise = githubPage (owner <> "/" <> stripGit name) rest
    githubKind _ = LinkSkip "a GitHub address with no repository"

    githubPage repo rest =
      case rest of
        [] -> LinkRepo repo
        "blob" : parts | ref : path@(_ : _) <- fileParts parts -> LinkBlob repo ref (joinPath path)
        "tree" : parts | ref : path <- fileParts parts -> LinkTree repo ref (joinPath path)
        "commit" : sha : _ -> LinkCommit repo sha
        "releases" : "tag" : tag@(_ : _) -> LinkRelease repo (joinPath tag)
        "pull" : number : _
          | Just commentId <- commentIdOf fragment -> LinkIssueComment repo commentId
          | Just n <- readSome number -> LinkPull repo n
          | otherwise -> LinkWeb
        "pulls" : number : _
          | Just n <- readSome number -> LinkPull repo n
          | otherwise -> LinkWeb
        "issues" : number : _
          | Just commentId <- commentIdOf fragment -> LinkIssueComment repo commentId
          | Just n <- readSome number -> LinkIssue repo n
          | otherwise -> LinkWeb
        "actions" : "runs" : number : _
          | Just n <- readSome number -> LinkActionRun repo n
          | otherwise -> LinkWeb
        "compare" : parts | versions@(_ : _) <- fileParts parts, not (hasDotPart versions) -> LinkCompare repo (joinPath versions)
        _ -> LinkPage repo

    -- a file's name and a version are written with percent escapes
    fileParts = map percentDecoded . pathParts . joinPath

    registryKind make word (word' : name : version : _)
      | word' == word
      , "@" `T.isPrefixOf` name
      , version /= "v" =
          make (name <> "/" <> version)
    registryKind make word (word' : name : _)
      | word' == word = make name
    registryKind _ _ _ = LinkWeb

joinPath :: [Text] -> Text
joinPath = T.intercalate "/"

-- | The parts of a path between its slashes, empty ones left out.
pathParts :: Text -> [Text]
pathParts = filter (not . T.null) . T.splitOn "/"

-- | An address without its trailing slashes, as the checks key it.
normaliseUrl :: Text -> Text
normaliseUrl = T.dropWhileEnd (== '/')

-- | Whether an address is one of the web, whatever the case of its scheme.
isWeb :: Text -> Bool
isWeb = matches (regexI "^https?://")

readSome :: Text -> Maybe Int
readSome = readMaybe . T.unpack

-- | The id of an @#issuecomment-123@ fragment.
commentIdOf :: Text -> Maybe Int
commentIdOf fragment =
  case T.stripPrefix "issuecomment-" (snd (T.breakOn "issuecomment-" fragment)) of
    Just rest -> readSome (T.takeWhile isDigit rest)
    Nothing -> Nothing

isDigit :: Char -> Bool
isDigit c = c >= '0' && c <= '9'

-- | Percent escapes that change the shape of a path: a scope's slash and an at sign.
decodeSegment :: Text -> Text
decodeSegment =
  T.replace "%40" "@"
    . T.replace "%2F" "/"
    . T.replace "%2f" "/"

-- | A part of a file's path, the name of a section or the versions of a
-- comparison, with the rest of its percent escapes decoded, each once; one
-- that does not decode to UTF-8 is kept as written.
percentDecoded :: Text -> Text
percentDecoded part = fromRight part (TE.decodeUtf8' (urlDecode False (TE.encodeUtf8 part)))
