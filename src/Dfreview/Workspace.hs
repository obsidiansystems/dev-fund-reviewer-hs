-- | The delivered code on disk: each target's repository unpacked once at
-- its delivered commit, read by path and searched by words. Nothing in a
-- workspace is run; a read that leaves the repository folder is refused.
module Dfreview.Workspace
  ( Workspace
  , openWorkspace
  , localWorkspace
  , workspaceFiles
  , workspaceRead
  , workspaceText
  , workspaceSearch
  , searchCap
  , skipFolders
  , skippedFolders
  , workspaceProblems
  , workspaceUnread
  , archiveOf
  , whyUnread
  , Hit (..)
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (foldM, forM)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.GitHub (GhError (..), describeError, readWaits)
import Dfreview.Http (Http (..), Response (..), httpGetWith)
import Dfreview.Markdown (shownChars, shownFile)
import Dfreview.Pdf (isPdf, pdfLimits, pdfText)
import Dfreview.Text (linesOf)
import Dfreview.Types.Artifacts (UnreadRepo (..))
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Workspace.Archive (ArchiveLimits (..), unpackArchive)
import System.Directory
  ( createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getFileSize
  , listDirectory
  , pathIsSymbolicLink
  , removePathForcibly
  , renameDirectory
  )
import System.FilePath (isAbsolute, splitDirectories, takeDirectory, (</>))

-- | The bytes of one archive GitHub serves at most; an archive larger than
-- this is refused, so that a repository cannot fill the disk.
archiveCap :: Int
archiveCap = 150 * 1024 * 1024

-- | The longest the download of one archive may take, every new try
-- included: two minutes.
archiveSeconds :: Int
archiveSeconds = 120

-- | What one archive may unpack to: 2 GB of files, and 200,000 entries. A
-- small archive can unpack to a thousand times its size.
unpackedCap :: ArchiveLimits
unpackedCap = ArchiveLimits{archiveMaxBytes = 2 * 1024 * 1024 * 1024, archiveMaxEntries = 200_000}

-- | A text file a read or a search takes, at most; larger files are build
-- outputs or data, not code to read.
fileCap :: Integer
fileCap = 1024 * 1024

-- | Folders of build output, dependencies and caches, which a search
-- skips, by name at any depth.
skipFolders :: [FilePath]
skipFolders = ["node_modules", "target", "dist", "build", "vendor", ".git"]

-- | The folders of a path that a search skips.
skippedFolders :: FilePath -> [FilePath]
skippedFolders = filter (`elem` skipFolders) . splitDirectories . takeDirectory

-- | The most hits a search returns.
searchCap :: Int
searchCap = 200

-- | The delivered repositories, each unpacked on disk at its delivered
-- commit, with why a repository could not be read.
data Workspace = Workspace
  { workspaceRoot :: FilePath
  , workspaceByRepo :: Map Text FilePath
  -- ^ The folder each delivered repository was unpacked into.
  , workspaceFilesOf :: Map Text [FilePath]
  -- ^ The paths of each repository, read when it was unpacked.
  , workspaceWhy :: Map Text GhError
  -- ^ Why a repository could not be read.
  }

-- | Download each target's archive into a folder, once. A repository whose
-- folder is already there is not downloaded again, so a second call of a
-- review reads what the first unpacked.
openWorkspace :: Http -> FilePath -> [Target] -> IO Workspace
openWorkspace http dir targets = do
  createDirectoryIfMissing True dir
  outcomes <- forM targets $ \target -> do
    let repo = targetRepo target
        folder = repoFolder dir repo
    here <- doesDirectoryExist folder
    unpacked <-
      if here
        then pure (Right folder)
        else do
          outcome <- unpack http folder target
          pure (fmap (const folder) outcome)
    pure (repo, unpacked)
  workspace <- localWorkspace dir [(repo, folder) | (repo, Right folder) <- outcomes]
  pure workspace{workspaceWhy = Map.fromList [(repo, why) | (repo, Left why) <- outcomes]}

-- | A workspace over folders that are already on disk, each given by its
-- repository name. The files of each folder are indexed now, so a read
-- needs no further listing.
localWorkspace :: FilePath -> [(Text, FilePath)] -> IO Workspace
localWorkspace dir pairs = do
  indexed <- forM pairs $ \(repo, folder) -> do
    paths <- walkFrom folder
    pure (repo, folder, paths)
  pure
    Workspace
      { workspaceRoot = dir
      , workspaceByRepo = Map.fromList [(repo, folder) | (repo, folder, _) <- indexed]
      , workspaceFilesOf = Map.fromList [(repo, paths) | (repo, _, paths) <- indexed]
      , workspaceWhy = Map.empty
      }

-- | The folder of one delivered repository in the run folder.
repoFolder :: FilePath -> Text -> FilePath
repoFolder dir repo = dir </> T.unpack (T.replace "/" "-" repo)

-- | One repository: download the archive, with the new tries of a read of
-- GitHub, and unpack it into the folder. The archive is unpacked beside the
-- folder and renamed into place, so a folder that is there is a whole one.
unpack :: Http -> FilePath -> Target -> IO (Either GhError ())
unpack http folder target = do
  downloaded <- httpGetWith http{httpMaxBytes = archiveCap, httpSeconds = archiveSeconds} readWaits (archiveUrl target)
  case archiveOf downloaded of
    Left err -> pure (Left err)
    Right archive -> do
      removePathForcibly staging
      unpacked <- unpackArchive unpackedCap (BL.fromStrict archive) staging
      case unpacked of
        Left why -> Left (GhFailed why) <$ removePathForcibly staging
        Right () -> Right () <$ renameDirectory staging folder
  where
    staging = folder <> ".partial"

-- | The archive that a download gave, or why there is none.
archiveOf :: Either Text Response -> Either GhError BS.ByteString
archiveOf (Left why) = Left (GhFailed why)
archiveOf (Right response)
  | status == 404 = Left GhNotFound
  | status /= 200 = Left (GhStatus status "")
  | responseCut response = Left (GhFailed "the archive is larger than the review reads")
  | otherwise = Right (responseBody response)
  where
    status = responseStatus response

-- | The archive of a repository at a commit.
archiveUrl :: Target -> Text
archiveUrl target = "https://codeload.github.com/" <> targetRepo target <> "/tar.gz/" <> targetSha target

-- | The entries of a folder, sorted.
entriesOf :: FilePath -> IO [FilePath]
entriesOf dir = do
  outcome <- try (listDirectory dir)
  pure $ case outcome of
    Left (_ :: SomeException) -> []
    Right entries -> sort entries

-- | The paths under a folder, relative to it, sorted; links left out.
walkFrom :: FilePath -> IO [FilePath]
walkFrom folder = walk ""
  where
    walk relative = do
      names <- entriesOf (folder </> relative)
      concat <$> mapM (entry relative) names
    entry relative name = do
      let path = if null relative then name else relative </> name
          absolute = folder </> path
      isLink <- pathIsSymbolicLink absolute
      isDir <- doesDirectoryExist absolute
      if isLink
        then pure []
        else
          if isDir
            then walk path
            else pure [path]

-- | The paths of a delivered repository, relative to its folder; 'Nothing'
-- for a repository that is not delivered or could not be read.
workspaceFiles :: Workspace -> Text -> Maybe [FilePath]
workspaceFiles ws repo = Map.lookup repo (workspaceFilesOf ws)

-- | Whether a relative path stays in the repository folder: no absolute
-- path and no step out of it.
inside :: FilePath -> FilePath -> Bool
inside _folder path =
  not (null path)
    && not (isAbsolute path)
    && notElem ".." segments
  where
    segments = filter (not . null) (splitOnSlash path)
    splitOnSlash = foldr step []
    step c acc
      | c == '/' = [] : acc
      | otherwise = case acc of
          (current : rest) -> (c : current) : rest
          [] -> [[c]]

-- | A text file of a delivered repository, up to 1 MB, decoded; 'Nothing'
-- for a file that 'fileBytes' does not give, for a PDF, and for one that
-- holds a null byte (which a text file does not).
workspaceRead :: Workspace -> Text -> FilePath -> IO (Maybe Text)
workspaceRead ws repo path = (decoded =<<) <$> fileBytes fileCap ws repo path
  where
    decoded bytes
      | isPdf bytes || BS.elem 0 bytes = Nothing
      | otherwise = Just (TE.decodeUtf8Lenient bytes)

-- | The text of a file of a delivered repository: a text file as
-- 'workspaceRead' reads it, or the words of a PDF ('pdfText') that has at most
-- as many bytes as given. When there is none to read, why.
workspaceText :: Int -> Workspace -> Text -> FilePath -> IO (Either Text Text)
workspaceText pdfCap ws repo path
  | Map.notMember repo (workspaceByRepo ws) = pure (Left "the review read no repository of that name")
  | otherwise =
      workspaceRead ws repo path >>= \case
        Just text -> pure (Right text)
        Nothing ->
          fileBytes (toInteger pdfCap) ws repo path >>= \case
            Just bytes | isPdf bytes -> pdfText pdfLimits bytes
            _ -> pure (Left "the file is not there, is neither text nor a PDF, or is larger than the review reads")

-- | The bytes of a file of a delivered repository; 'Nothing' when the
-- repository is not delivered, the path leaves the folder, or the file
-- cannot be read, is a link or a directory, or has more bytes than given.
fileBytes :: Integer -> Workspace -> Text -> FilePath -> IO (Maybe BS.ByteString)
fileBytes cap ws repo path
  | not (inside (Map.findWithDefault "" repo (workspaceByRepo ws)) path) = pure Nothing
  | otherwise = case Map.lookup repo (workspaceByRepo ws) of
      Nothing -> pure Nothing
      Just folder -> either (\(_ :: SomeException) -> Nothing) id <$> try (readIn (folder </> path))
  where
    readIn file = do
      exists <- doesFileExist file
      isLink <- pathIsSymbolicLink file
      size <- getFileSize file
      if exists && not isLink && size <= cap
        then Just <$> BS.readFile file
        else pure Nothing

-- | A line that holds the words, with its path and number.
data Hit = Hit {hitPath :: FilePath, hitLine :: Int, hitText :: Text}
  deriving stock (Eq, Show)

-- | Every line of a repository's text files that holds the words, without
-- case; at most 200 hits, paths in their sorted order. Text files of the
-- repository, up to 1 MB, links and skipped folders left out. Each file is
-- read as GitHub shows it ('shownFile'), so words in its hidden text are not
-- found.
workspaceSearch :: Workspace -> Text -> Text -> IO [Hit]
workspaceSearch ws repo words' = case workspaceFiles ws repo of
  Nothing -> pure []
  Just paths -> foldM more [] (filter (null . skippedFolders) paths)
  where
    -- no file is read once there are enough hits
    more hits relative
      | length hits >= searchCap = pure hits
      | otherwise = take searchCap . (hits <>) <$> hitsIn relative
    wanted = T.toLower (shownChars words')
    hitsIn relative = do
      text <- workspaceRead ws repo relative
      pure $ case text of
        Nothing -> []
        Just content ->
          [ Hit relative n line
          | (n, line) <- zip [1 :: Int ..] (linesOf (shownFile (T.pack relative) content))
          , wanted `T.isInfixOf` T.toLower line
          ]

-- | Repositories that could not be read, each with why.
workspaceProblems :: Workspace -> [UnreadRepo]
workspaceProblems = map (uncurry UnreadRepo) . Map.toList . fmap whyUnread . workspaceWhy

-- | Why a repository could not be read, in words. Those of a failure say by
-- themselves what failed.
whyUnread :: GhError -> Text
whyUnread = \case
  GhFailed why -> why
  err -> describeError err

-- | Why a delivered repository could not be read, or 'Nothing' when it was.
workspaceUnread :: Workspace -> Text -> Maybe GhError
workspaceUnread ws repo = Map.lookup repo (workspaceWhy ws)
