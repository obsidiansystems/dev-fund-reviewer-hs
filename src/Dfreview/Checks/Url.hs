-- | How a link in a delivery report is read. The classification is pure and
-- knows only what the address says: which host it is on, which kind of page
-- it names, and the parts of it a check needs (a repository, a ref, a path,
-- a number). What exists behind the address is decided by the reader.
module Dfreview.Checks.Url
  ( LinkKind (..)
  , classifyLink
  , linkRepo
  , stripWww
  ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

-- | The kinds of address a delivery report cites, with the parts a check
-- reads from them.
data LinkKind
  = -- | A repository's own page, @owner\/name@.
    LinkRepo Text
  | -- | A file at a ref: repository, ref, path.
    LinkBlob Text Text Text
  | -- | A folder (or a repository) at a ref: repository, ref, path (empty for the root).
    LinkTree Text Text Text
  | -- | A commit: repository, hash as written.
    LinkCommit Text Text
  | -- | A release tag: repository, tag.
    LinkRelease Text Text
  | -- | A pull request: repository, number.
    LinkPull Text Int
  | -- | An issue: repository, number.
    LinkIssue Text Int
  | -- | One comment of an issue or pull request: repository, comment id.
    LinkIssueComment Text Int
  | -- | A GitHub Actions run: repository, run id.
    LinkActionRun Text Int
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
  _ -> Nothing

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
        let segments = map decodeSegment (nonEmpty (T.splitOn "/" path))
         in kindOf (stripWww host) segments fragment
  where
    url = T.strip raw
    isScheme prefix = T.toLower prefix `T.isPrefixOf` T.toLower url

-- | The host, the path without its first slash, and the fragment.
schemeOf :: Text -> Maybe (Text, Text, Text)
schemeOf url =
  let (before, after) = T.breakOn "#" url
      fragment = T.drop 1 after
      rest = dropScheme before
      (host, path) = T.breakOn "/" rest
   in if T.null rest || T.null host
        then Nothing
        else Just (host, T.drop 1 path, fragment)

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

kindOf :: Text -> [Text] -> Text -> LinkKind
kindOf host segments fragment =
  case host of
    "github.com" -> githubKind segments
    "npmjs.com" -> registryKind LinkNpm "package" segments
    "crates.io" -> registryKind LinkCrates "crates" segments
    "pypi.org" -> registryKind LinkPypi "project" segments
    _ -> LinkWeb
  where
    -- neither an owner nor a repository's name holds a slash, so an address
    -- that escapes one there names no repository
    githubKind (owner : name : _)
      | T.any (== '/') (owner <> name) = LinkWeb
    githubKind (owner : name : "issues" : "comments" : idText : _)
      | Just commentId <- readSome idText = LinkIssueComment (owner <> "/" <> name) commentId
    githubKind (owner : name : rest)
      | T.null owner || T.null name = LinkSkip "a GitHub address with no repository"
      | otherwise = githubPage (owner <> "/" <> name) rest
    githubKind _ = LinkSkip "a GitHub address with no repository"

    githubPage repo rest =
      case rest of
        [] -> LinkRepo repo
        "blob" : ref : path | not (null path) -> LinkBlob repo ref (joinPath path)
        "tree" : ref : path -> LinkTree repo ref (joinPath path)
        "commit" : sha : _ -> LinkCommit repo sha
        "releases" : "tag" : tag : _ -> LinkRelease repo tag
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
        _ -> LinkRepo repo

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

nonEmpty :: [Text] -> [Text]
nonEmpty = filter (not . T.null)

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
