-- | Unpacking the archive of a delivered repository, as GitHub serves it:
-- a gzipped tar with one top folder, which is left out, so that the
-- repository's own files land in the folder given.
--
-- The archive is the team's, so nothing about it is trusted:
--
-- * Only regular files and folders are written. Links, devices and pipes
--   are left out, so nothing in the unpacked tree can point outside it.
-- * A file or folder whose path is absolute or holds @..@ refuses the
--   whole archive. The @tar@ library decides that, not this module.
-- * The sizes of the files are added up before each is written, and the
--   entries are counted. An archive over either limit is refused, so that
--   a small download cannot fill the disk.
module Dfreview.Workspace.Archive
  ( ArchiveLimits (..)
  , unpackArchive
  ) where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Check (checkEntrySecurity)
import Codec.Archive.Tar.Entry qualified as Entry
import Codec.Compression.GZip qualified as GZip
import Codec.Compression.Zlib.Internal (DecompressError)
import Control.Exception (IOException, try)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing)
import System.FilePath (joinPath, splitDirectories, takeDirectory, (</>))

-- | How much an archive may unpack to.
data ArchiveLimits = ArchiveLimits
  { archiveMaxBytes :: Integer
  -- ^ The bytes of all its files together.
  , archiveMaxEntries :: Int
  -- ^ Its entries of every kind.
  }

-- | Unpack a gzipped tar into a folder, or say why it was refused. A
-- refused archive may have left files behind; the caller removes the
-- folder.
--
-- Two faults show only while the archive is read, as exceptions: gzip
-- that is damaged or ends early, and a file that cannot be written, for
-- example because the archive names a file and then a file below it.
-- Both are refusals of the archive.
unpackArchive :: ArchiveLimits -> BL.ByteString -> FilePath -> IO (Either Text ())
unpackArchive limits bytes folder = do
  outcome <- try (try (entries 0 0 (Tar.decodeLongNames (Tar.read (GZip.decompress bytes)))))
  pure $ case outcome of
    Left (fault :: DecompressError) -> Left ("the archive does not read to its end as gzip: " <> firstLine (show fault))
    Right (Left (fault :: IOException)) -> Left ("a file of the archive could not be written: " <> firstLine (show fault))
    Right (Right result) -> result
  where
    entries :: Integer -> Int -> Tar.GenEntries BL.ByteString FilePath FilePath (Either Tar.FormatError Tar.DecodeLongNamesError) -> IO (Either Text ())
    entries total count = \case
      Tar.Done -> pure (Right ())
      Tar.Fail fault -> pure (Left ("the archive does not read as tar: " <> firstLine (either show show fault)))
      Tar.Next entry rest
        | count >= archiveMaxEntries limits -> pure (Left ("the archive holds more than " <> T.pack (show (archiveMaxEntries limits)) <> " entries"))
        | otherwise -> case Entry.entryContent entry of
            Entry.NormalFile content size
              | total + fromIntegral size > archiveMaxBytes limits -> pure (Left ("the archive unpacks to more than " <> T.pack (show (archiveMaxBytes limits)) <> " bytes"))
              | otherwise -> written entry rest (total + fromIntegral size) count $ \path -> do
                  createDirectoryIfMissing True (takeDirectory path)
                  BL.writeFile path content
            Entry.Directory -> written entry rest total count (createDirectoryIfMissing True)
            _ -> entries total (count + 1) rest

    -- Write one file or folder, unless its path is unsafe or it is the
    -- archive's own top folder.
    written entry rest total count write = case checkEntrySecurity entry of
      Just unsafe -> pure (Left ("the archive holds a path that leaves its folder: " <> firstLine (show unsafe)))
      Nothing -> do
        mapM_ (write . (folder </>)) (belowTop (Entry.entryTarPath entry))
        entries total (count + 1) rest

-- | A path of the archive without its first folder; nothing for that
-- folder itself.
belowTop :: FilePath -> Maybe FilePath
belowTop path = case splitDirectories path of
  _top : rest@(_ : _) -> Just (joinPath rest)
  _ -> Nothing

firstLine :: String -> Text
firstLine = T.take 200 . T.pack . takeWhile (/= '\n')
