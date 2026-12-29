-- | Every way the verify job reads the world: the delivered code, pages,
-- package registries, GitHub's API, Scan and the logs of runs.
--
-- The job builds one 'Sources' record and hands it to the claim checker.
-- Each answer is read once and remembered, so a claim and the sentence
-- that cites it see the same bytes.
module Dfreview.Verify.Sources
  ( Sources (..)
  , Release (..)
  , Facts (..)
  , liveSources
  , configuredScan
  , keptLogs
  , sourcesAsOf
  , publishedReleases
  , otherFundPage
  , isScanPath
  ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM, guard, mfilter)
import Data.Aeson (FromJSON (..), Value, eitherDecodeStrict', withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (parseEither)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.Foldable (asum)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (dropWhileEnd, find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Dfreview.AsOf (itemsAt)
import Dfreview.Checks.Url (pathParts, sameRepo, stripGit, stripWww, threadOf)
import Dfreview.Config (ThirdParties, fundRepo)
import Dfreview.GitHub (GhError (..), GitHub, describeError, ghGet, ghGetAll, issuePath, logUnread)
import Dfreview.Http (Http (..), Response (..), httpGet, plainAddress)
import Dfreview.Json (sha256Hex)
import Dfreview.Page (Page (..), readPage)
import Dfreview.Page.Pull (withChangedFiles)
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.Registry (Published (..), versionHistory)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Claim (Ecosystem)
import Dfreview.Types.Milestone (Context (..), IssueRef (..))
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..))
import Dfreview.Workspace (Hit, openWorkspace, workspaceFiles, workspaceSearch, workspaceText, workspaceUnread)
import Network.HTTP.Types.URI (parseQueryText)
import Network.URI (URI (..), URIAuth (..), unEscapeString)
import System.Environment (lookupEnv)
import System.FilePath (takeFileName, (</>))

-- | A release or a tag of a repository, as GitHub lists it.
data Release = Release
  { releaseTag :: Text
  -- ^ The tag name, as GitHub writes it.
  , releaseAt :: Maybe UTCTime
  -- ^ When a release was published; 'Nothing' for a tag with no release.
  , releaseIsRelease :: Bool
  -- ^ Whether GitHub lists a release of this name, not only a tag.
  }
  deriving stock (Eq, Show)

-- | Every way the claim checker reads the world. Tests give canned answers.
data Sources = Sources
  { sourceFiles :: Text -> Maybe [FilePath]
  -- ^ The paths of a delivered repository, or 'Nothing' when it was not read.
  , sourceUnread :: Text -> Maybe GhError
  -- ^ Why a delivered repository was not read, or 'Nothing' when it was.
  , sourceFile :: Text -> FilePath -> IO (Either Text Text)
  -- ^ The text of a file of a delivered repository, for a PDF the words of its pages, or why there is
  -- none to read.
  , sourceSearch :: Text -> Text -> IO [Hit]
  -- ^ The lines of a delivered repository that hold the words.
  , sourcePage :: Text -> IO (Either Text Page)
  -- ^ A web page as a reader sees it. The text of a pull request's page starts with the files it
  -- changes, and that of a comparison with its files and commits.
  , sourceVersions :: Ecosystem -> Text -> IO (Either Text [Published])
  -- ^ Every version of a package on its registry.
  , sourceReleases :: Text -> IO (Either Text [Release])
  -- ^ The releases and tags of a repository.
  , sourceGitHub :: Text -> IO (Either Text Value)
  -- ^ What GitHub's API answers to a path, such as @repos\/owner\/name@.
  , sourceScan :: Text -> IO (Either Text Value)
  -- ^ A Scan answer to a path.
  , sourceLog :: Text -> IO (Maybe Text)
  -- ^ A run's log, by the name its record gives, when its bytes have the digest the host signed.
  }

-- | What a review already knows, which claims may point into.
data Facts = Facts
  { factsContext :: Context
  -- ^ The promise, the report and the delivered commits.
  , factsChecks :: [Check]
  -- ^ What the checks job found.
  , factsRuns :: [RunRecord]
  -- ^ What the test environment ran.
  , factsThirdParties :: ThirdParties
  -- ^ The GitHub accounts and hosts whose word is a third party's.
  }

-- | Sources that read GitHub, the web, the registries, the delivered code on disk, Scan (when @DFREVIEW_SCAN_URL@ is set)
-- and the logs folder of a run folder. Each answer is read once and remembered.
liveSources :: GitHub -> Http -> FilePath -> Facts -> IO Sources
liveSources gh http runFolder facts = do
  workspace <- openWorkspace http (runFolder </> "workspace") (contextTargets (factsContext facts))
  scan <- configuredScan
  memo <- newMemo
  pure
    Sources
      { sourceFiles = workspaceFiles workspace
      , sourceUnread = workspaceUnread workspace
      , sourceFile = \repo path -> remember (memoFilesOf memo) (repo, path) (workspaceText (httpMaxBytes http) workspace repo path)
      , sourceSearch = \repo name -> remember (memoSearches memo) (repo, name) (workspaceSearch workspace repo name)
      , sourcePage = \url -> remember (memoPages memo) url (readPage http url >>= traverse (withChangedFiles gh))
      , sourceVersions = \eco name -> remember (memoVersions memo) (eco, name) (versionHistory http eco name)
      , sourceReleases = \repo -> remember (memoReleases memo) repo (releaseList gh repo)
      , sourceGitHub = \path -> remember (memoGitHub memo) path (gitHubAnswer gh path)
      , sourceScan = \path -> remember (memoScans memo) path (scanAnswer http scan path)
      , sourceLog = \name -> remember (memoLogs memo) name (logAnswer runFolder (factsRuns facts) name)
      }

-- | The sources of a review with this cutoff, if it has one. A page of the
-- Fund's repository is known by the address that answered, since a link
-- elsewhere can lead there. One that 'otherFundPage' names is not read, and
-- under a cutoff no thread of the Fund's is: its page shows what came later.
-- Neither is an issue or a pull request elsewhere that was opened after it,
-- in which a reviewer may judge the delivery, nor a package version or a
-- release that was published after it. A tag stays, as GitHub's list of tags
-- gives no time.
sourcesAsOf :: Facts -> Maybe UTCTime -> Sources -> Sources
sourcesAsOf facts cutoff sources =
  sources
    { sourcePage = \url -> sourcePage sources url >>= either (pure . Left) (shown url)
    , sourceVersions = \ecosystem name -> fmap (itemsAt cutoff (Just . publishedAt)) <$> sourceVersions sources ecosystem name
    , sourceReleases = fmap (fmap (itemsAt cutoff releaseAt)) . sourceReleases sources
    }
  where
    shown url page
      | isJust cutoff && isJust (fundPage address) = pure (Left "it can show what was written in the Fund's repository after the cutoff")
      | Just why <- otherFundPage facts address = pure (Left why)
      | Just end <- cutoff
      , Just thread <- asum (map threadOf [url, address]) =
          (>>= openedBy end page) <$> sourceGitHub sources (uncurry issuePath thread)
      | otherwise = pure (Right page)
      where
        address = pageAddress page
    openedBy end page thread = case parseEither (withObject "thread" (.: "created_at")) thread of
      Right opened | opened <= end -> Right page
      Right _ -> Left "it was opened after the cutoff"
      Left _ -> Left "GitHub's answer does not say when it was opened"

-- | Why a review does not read the page at an address when it can show another
-- milestone or proposal of the Fund; 'Nothing' for the thread of the review's
-- own issue, for the files of the Fund's repository and for every other address.
otherFundPage :: Facts -> Text -> Maybe Text
otherFundPage facts url = do
  page <- fundPage url
  guard (take 2 page /= ["issues", T.pack (show (issueRefNumber (contextIssue (factsContext facts))))])
  pure "it can show another issue, pull request or discussion of the Fund, which this review does not read, or it is an address of GitHub's API that names no other repository"

-- | What stands after the Fund's repository in an address whose page can show
-- how a milestone was judged, such as @issues@ and @7@: any page there but the
-- first and those of 'openKinds'. Of GitHub's API every address counts that
-- names no other repository, with nothing after it, since a search or a
-- repository's number leads to a thread too. So does GitHub's own search,
-- which also answers the search page of any repository. A site that copies
-- pages, such as an archive of the web, holds the address of the copied page
-- in its own path or query, so both are read to their end. A file elsewhere in
-- a folder named @api.github.com@ counts with them.
fundPage :: Text -> Maybe [Text]
fundPage url = do
  address <- plainAddress url
  host <- uriRegName <$> uriAuthority address
  let path = T.pack (unEscapeString (dropWhileEnd (== '.') host <> uriPath address))
      query = concat [name : maybeToList value | (name, value) <- parseQueryText (BSC.pack (uriQuery address))]
  asum (map (threadPage . parts) (path : query))
  where
    -- the port, the query and the section of a copied address are no part of its path
    parts = map (stripWww . T.takeWhile (`notElem` (":?#" :: String))) . pathParts
    threadPage = \case
      "raw.githubusercontent.com" : _ -> Nothing
      "api.github.com" : "repos" : owner : repo : _ | not (isFund owner repo) -> Nothing
      "api.github.com" : _ -> Just []
      "github.com" : page@("search" : _) -> Just page
      owner : repo : page@(kind : _) | isFund owner repo, kind `notElem` openKinds -> Just page
      _ : rest -> threadPage rest
      [] -> Nothing
    -- the board of the milestones is a page of the organization
    isFund owner repo = any (sameRepo (owner <> "/" <> stripGit repo)) [fundRepo, "orgs/" <> T.takeWhile (/= '/') fundRepo]

-- | What GitHub calls, in an address, the files and folders of a repository, a
-- commit and the runs of its workflows, which show no issue.
openKinds :: [Text]
openKinds = ["blob", "tree", "raw", "blame", "commit", "actions"]

-- | One 'IORef' per kind of answer, so that a record's fields keep their
-- own types. A key is what the answer depends on.
data Memo = Memo
  { memoFilesOf :: IORef (Map (Text, FilePath) (Either Text Text))
  , memoSearches :: IORef (Map (Text, Text) [Hit])
  , memoPages :: IORef (Map Text (Either Text Page))
  , memoVersions :: IORef (Map (Ecosystem, Text) (Either Text [Published]))
  , memoReleases :: IORef (Map Text (Either Text [Release]))
  , memoGitHub :: IORef (Map Text (Either Text Value))
  , memoScans :: IORef (Map Text (Either Text Value))
  , memoLogs :: IORef (Map Text (Maybe Text))
  }

newMemo :: IO Memo
newMemo = do
  files <- newIORef Map.empty
  searches <- newIORef Map.empty
  pages <- newIORef Map.empty
  versions <- newIORef Map.empty
  releases <- newIORef Map.empty
  github <- newIORef Map.empty
  scans <- newIORef Map.empty
  logs <- newIORef Map.empty
  pure
    Memo
      { memoFilesOf = files
      , memoSearches = searches
      , memoPages = pages
      , memoVersions = versions
      , memoReleases = releases
      , memoGitHub = github
      , memoScans = scans
      , memoLogs = logs
      }

-- | The answer for a key, read once. The second call returns what the first
-- stored, even when the answer was a failure.
remember :: Ord k => IORef (Map k v) -> k -> IO v -> IO v
remember cell key compute = do
  stored <- readIORef cell
  case Map.lookup key stored of
    Just answer -> pure answer
    Nothing -> do
      answer <- compute
      modifyIORef' cell (Map.insert key answer)
      pure answer

-- GitHub releases and tags ----------------------------------------------

-- | What GitHub's API answers to a path. When it could not be read, the
-- model is not given it and a claim that needs it is only stated, so a line
-- in the job's log says why. That GitHub does not have the path is an answer.
gitHubAnswer :: GitHub -> Text -> IO (Either Text Value)
gitHubAnswer gh path = do
  answer <- ghGet gh path
  case answer of
    Left err
      | err /= GhNotFound ->
          logUnread ("GitHub's answer to " <> path) "the model is not given it, and a claim that needs it is only stated" err
    _ -> pure ()
  pure (first describeError answer)

data ReleaseEntry = ReleaseEntry
  { releaseEntryTag :: Text
  , releaseEntryAt :: Maybe UTCTime
  , releaseEntryDraft :: Bool
  }
  deriving stock (Eq, Show)

instance FromJSON ReleaseEntry where
  parseJSON = withObject "release" $ \o -> do
    tag <- o .: "tag_name"
    at <- o .:? "published_at"
    draft <- o .:? "draft" .!= False
    pure ReleaseEntry{releaseEntryTag = tag, releaseEntryAt = at, releaseEntryDraft = draft}

newtype TagEntry = TagEntry {tagEntryName :: Text}
  deriving stock (Eq, Show)

instance FromJSON TagEntry where
  parseJSON = withObject "tag" $ \o -> TagEntry <$> o .: "name"

-- | Every page of a repository's releases, at most ten: a longer list is an
-- error, never a part of it. A draft is not published, so it is left out.
publishedReleases :: GitHub -> Text -> IO (Either GhError [Release])
publishedReleases gh repo = fmap published <$> ghGetAll gh 10 ("repos/" <> repo <> "/releases")
  where
    published entries =
      [ Release{releaseTag = tag, releaseAt = at, releaseIsRelease = True}
      | ReleaseEntry{releaseEntryTag = tag, releaseEntryAt = at, releaseEntryDraft = False} <- entries
      ]

-- | A repository's releases ('publishedReleases') and every page of its tags,
-- as many at most.
releaseList :: GitHub -> Text -> IO (Either Text [Release])
releaseList gh repo = do
  releases <- publishedReleases gh repo
  tags <- ghGetAll gh 10 ("repos/" <> repo <> "/tags")
  pure $ case (releases, tags) of
    (Left err, _) -> Left (describeError err)
    (_, Left err) -> Left (describeError err)
    (Right rs, Right ts) -> Right (rs <> map asTag ts)
  where
    asTag (TagEntry name) = Release{releaseTag = name, releaseAt = Nothing, releaseIsRelease = False}

-- Scan -------------------------------------------------------------------

-- | The address of the Scan that @DFREVIEW_SCAN_URL@ names, without a
-- closing slash, for the code checks and for the claims. An empty or blank
-- setting names none, as a workflow gives an empty one for a repository
-- variable that is not set.
configuredScan :: IO (Maybe Text)
configuredScan = mfilter (not . T.null) . fmap address <$> lookupEnv "DFREVIEW_SCAN_URL"
  where
    address = T.dropWhileEnd (== '/') . T.strip . T.pack

-- | Whether the bot may ask Scan for a path: a versioned API path of at
-- most 300 characters, and no step back up the tree.
isScanPath :: Text -> Bool
isScanPath path = T.length path <= 300 && matches scanPath path && not (".." `T.isInfixOf` path)

-- | One line of plain characters and percent codes. No code stands for a
-- dot or a percent sign, so that no step up the tree is hidden in one.
scanPath :: Regex
scanPath = regex "\\A/v[0-9]/(?:[A-Za-z0-9_./:-]|%(?!2[5Ee])[0-9A-Fa-f]{2})+\\z"

-- | One GET of a Scan answer, as JSON.
scanAnswer :: Http -> Maybe Text -> Text -> IO (Either Text Value)
scanAnswer http base path
  | not (isScanPath path) = pure (Left ("a Scan path looks like /v1/... and does not step back up the tree: " <> path))
  | otherwise = case base of
      Nothing -> pure (Left "Scan is not configured for this review")
      Just url -> do
        answer <- httpGet http (url <> path)
        pure $ case answer of
          Left why -> Left ("the Scan request to " <> path <> " failed: " <> why)
          Right response
            | responseStatus response /= 200 ->
                Left ("Scan answered " <> T.pack (show (responseStatus response)) <> " for " <> path)
            | otherwise -> case eitherDecodeStrict' (responseBody response) of
                Left err -> Left ("the Scan answer to " <> path <> " could not be read: " <> T.pack err)
                Right value -> Right value

-- Logs -------------------------------------------------------------------

-- | The names of the runs' logs that the run folder holds with the sha256
-- the host signed. In GitHub Actions the folder has them from the artifact
-- @dfreview-sandbox@, which keeps only the logs the sandbox job could
-- fetch with that sha256.
keptLogs :: FilePath -> [RunRecord] -> IO [Text]
keptLogs runFolder runs = map logName <$> filterM (fmap isJust . signedLog runFolder) (mapMaybe recordLog runs)

-- | The bytes of a run's log, when a run record names that log and the
-- file has the sha256 the host signed for it.
logAnswer :: FilePath -> [RunRecord] -> Text -> IO (Maybe Text)
logAnswer runFolder runs name =
  maybe (pure Nothing) (signedLog runFolder) (find ((== name) . logName) (mapMaybe recordLog runs))

-- | The bytes of a log in the run folder, when the file has the sha256 the
-- host signed for it.
signedLog :: FilePath -> LogFile -> IO (Maybe Text)
signedLog runFolder logFile
  | takeFileName fileName /= fileName || fileName == "." || fileName == ".." = pure Nothing
  | otherwise = do
      outcome <- try (BS.readFile path)
      pure $ case outcome of
        Left (_ :: IOException) -> Nothing
        Right bytes
          | sha256Hex bytes == logSha256 logFile -> Just (TE.decodeUtf8Lenient bytes)
          | otherwise -> Nothing
  where
    fileName = T.unpack (logName logFile)
    path = runFolder </> "logs" </> fileName
