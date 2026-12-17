-- | Where a pulled LocalNet version lives on the test host, and how it is
-- checked against the pins in the bot's repository.
--
-- Each pinned version has two files under @sandbox\/localnet\/\<version\>\/@:
-- @images.yaml@ names every container image by digest, and
-- @localnet.sha256sums@ lists the SHA-256 of every file of the release's
-- compose tree. A LocalNet starts only from a tree that matches the list.
module Dfreview.Sandbox.Localnet.Tree
  ( validVersion

    -- * Paths
  , pinsDir
  , imagesFile
  , sumsFile
  , versionDir
  , treeMember
  , treeDir

    -- * Checksums of a compose tree
  , sumsText
  , treeFiles
  , treeSums
  , treeProblem
  , notPinned

    -- * Images
  , imageRefs
  , pinnedByDigest
  ) where

import Control.Monad (forM)
import Data.ByteString qualified as BS
import Data.Char (isDigit)
import Data.List (nub, sort, sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Dfreview.Json (sha256Hex)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.Posix.Files (getSymbolicLinkStatus, isDirectory, isRegularFile)

-- | A Splice version is three numbers separated by dots. Nothing else is
-- ever used as part of a path or a URL.
validVersion :: Text -> Bool
validVersion text = case T.splitOn "." text of
  parts@[_, _, _] -> all (\part -> not (T.null part) && T.all isDigit part) parts
  _ -> False

-- | The folder of the bot's repository that holds the pins.
pinsDir :: FilePath -> FilePath
pinsDir root = root </> "sandbox" </> "localnet"

-- | The file that names a version's images by digest.
imagesFile :: FilePath -> Text -> FilePath
imagesFile pins version = pins </> T.unpack version </> "images.yaml"

-- | The file that lists the checksums of a version's compose tree.
sumsFile :: FilePath -> Text -> FilePath
sumsFile pins version = pins </> T.unpack version </> "localnet.sha256sums"

-- | The folder of one pulled version, under the host's LocalNet folder.
versionDir :: FilePath -> Text -> FilePath
versionDir bundles version = bundles </> T.unpack version

-- | The one folder of a release bundle that is extracted.
treeMember :: FilePath
treeMember = "splice-node/docker-compose/localnet"

-- | The compose tree of one pulled version.
treeDir :: FilePath -> Text -> FilePath
treeDir bundles version = versionDir bundles version </> treeMember

-- | The checksum list of a tree, in the format of @sha256sum@: one line
-- for each file, with its digest, two spaces, and its path from the tree's
-- root after @.\/@. Lines are ordered by the bytes of the path, so the same
-- tree always gives the same text.
sumsText :: [(FilePath, Text)] -> Text
sumsText files =
  T.unlines
    [ digest <> "  ./" <> T.pack path
    | (path, digest) <- sortOn (TE.encodeUtf8 . T.pack . ("./" <>) . fst) files
    ]

-- | The regular files under a folder, as paths from it. Symbolic links are
-- neither followed nor listed.
treeFiles :: FilePath -> IO [FilePath]
treeFiles top = go ""
  where
    go relative = do
      names <- listDirectory (top </> relative)
      found <- forM names $ \name -> do
        let path = if null relative then name else relative </> name
        status <- getSymbolicLinkStatus (top </> path)
        if isDirectory status
          then go path
          else pure [path | isRegularFile status]
      pure (concat found)

-- | The checksum list of the tree at a folder.
treeSums :: FilePath -> IO Text
treeSums top = do
  files <- treeFiles top
  digests <- forM files $ \path -> sha256Hex <$> BS.readFile (top </> path)
  pure (sumsText (zip files digests))

-- | Why a version cannot be started from the tree on this host, or
-- 'Nothing' when the tree is there and matches its pinned checksum list.
treeProblem :: FilePath -> FilePath -> Text -> IO (Maybe Text)
treeProblem pins bundles version
  | not (validVersion version) = pure (Just ("not a Splice version: " <> version))
  | otherwise = do
      pinned <- and <$> mapM doesFileExist [sumsFile pins version, imagesFile pins version]
      pulled <- doesDirectoryExist (treeDir bundles version)
      if not pinned
        then pure (Just (notPinned version))
        else
          if not pulled
            then pure (Just ("LocalNet " <> version <> " has not been pulled to this host"))
            else do
              wanted <- TIO.readFile (sumsFile pins version)
              found <- treeSums (treeDir bundles version)
              pure $
                if T.strip wanted == T.strip found
                  then Nothing
                  else Just ("the compose tree of LocalNet " <> version <> " on this host is not the pinned one")

-- | Why a version that the bot's repository does not pin cannot run.
notPinned :: Text -> Text
notPinned version = "the bot pins no images and compose tree for LocalNet " <> version

-- | The image references an @images.yaml@ names, each once, in order.
imageRefs :: Text -> [Text]
imageRefs yaml =
  sort . nub $
    [ T.strip reference
    | line <- T.lines yaml
    , Just reference <- [T.stripPrefix "image:" (T.stripStart line)]
    ]

-- | Whether an image reference names its image by digest. A reference by
-- tag alone could resolve to another image tomorrow.
pinnedByDigest :: Text -> Bool
pinnedByDigest = T.isInfixOf "@sha256:"
