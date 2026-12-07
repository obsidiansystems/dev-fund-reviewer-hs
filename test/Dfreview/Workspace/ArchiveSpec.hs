-- | Unpacking a repository's archive: what lands in the folder, and which
-- archives are refused. The archives are made here, with the same library
-- that reads them.
module Dfreview.Workspace.ArchiveSpec (spec) where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Entry
import Codec.Compression.GZip qualified as GZip
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Either (isLeft)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Workspace.Archive (ArchiveLimits (..), unpackArchive)
import System.Directory (doesDirectoryExist, doesFileExist, doesPathExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "unpackArchive" $ do
  it "writes the files below the archive's top folder" $ inTemp $ \dir -> do
    outcome <- unpackArchive roomy (archiveOf [folder "repo-abc/", file "repo-abc/README.md" "hello", folder "repo-abc/src/", file "repo-abc/src/Main.hs" "main"]) dir
    outcome `shouldBe` Right ()
    readFile (dir </> "README.md") `shouldReturn` "hello"
    readFile (dir </> "src" </> "Main.hs") `shouldReturn` "main"
    doesPathExist (dir </> "repo-abc") `shouldReturn` False

  it "makes the folders of a file whose folder the archive does not list" $ inTemp $ \dir -> do
    outcome <- unpackArchive roomy (archiveOf [file "top/a/b/c.txt" "deep"]) dir
    outcome `shouldBe` Right ()
    readFile (dir </> "a" </> "b" </> "c.txt") `shouldReturn` "deep"

  it "leaves links out, wherever they point" $ inTemp $ \dir -> do
    outcome <- unpackArchive roomy (archiveOf [file "top/kept.txt" "kept", link "top/out" "../../etc/passwd", hardLink "top/hard" "top/kept.txt"]) dir
    outcome `shouldBe` Right ()
    doesFileExist (dir </> "kept.txt") `shouldReturn` True
    mapM (doesPathExist . (dir </>)) ["out", "hard"] `shouldReturn` [False, False]

  it "refuses an archive that names a file and then a file below it" $ inTemp $ \dir -> do
    outcome <- unpackArchive roomy (archiveOf [file "top/a" "x", file "top/a/b" "y"]) dir
    outcome `shouldSatisfy` refusedWith "could not be written"

  it "refuses a file whose path climbs out of the folder" $ inTemp $ \dir -> do
    outcome <- unpackArchive roomy (archiveOf [file "top/../../evil.txt" "x"]) dir
    outcome `shouldSatisfy` refusedWith "leaves its folder"

  it "refuses a file with an absolute path" $ inTemp $ \dir -> do
    outcome <- unpackArchive roomy (archiveOf [file "/tmp/evil.txt" "x"]) dir
    outcome `shouldSatisfy` refusedWith "leaves its folder"

  it "refuses an archive whose files are larger than the limit together, before it writes the one that passes it" $ inTemp $ \dir -> do
    let limits = roomy{archiveMaxBytes = 10}
    outcome <- unpackArchive limits (archiveOf [file "top/a" "123456", file "top/b" "123456"]) dir
    outcome `shouldBe` Left "the archive unpacks to more than 10 bytes"
    doesFileExist (dir </> "b") `shouldReturn` False

  it "refuses an archive with more entries than the limit" $ inTemp $ \dir -> do
    let limits = roomy{archiveMaxEntries = 3}
    outcome <- unpackArchive limits (archiveOf [file ("top/f" <> show n) "x" | n <- [1 :: Int .. 4]]) dir
    outcome `shouldBe` Left "the archive holds more than 3 entries"

  it "refuses bytes that are not gzip" $ inTemp $ \dir -> do
    outcome <- unpackArchive roomy "not an archive" dir
    outcome `shouldSatisfy` isLeft

  it "refuses gzip that ends early" $ inTemp $ \dir -> do
    let whole = archiveOf [file "top/a" (replicate 5000 'a')]
    outcome <- unpackArchive roomy (BL.take (BL.length whole `div` 2) whole) dir
    outcome `shouldSatisfy` isLeft

  it "refuses gzip that holds no tar" $ inTemp $ \dir -> do
    outcome <- unpackArchive roomy (GZip.compress (BLC.pack (replicate 2000 'x'))) dir
    outcome `shouldSatisfy` refusedWith "does not read as tar"
    doesDirectoryExist (dir </> "x") `shouldReturn` False

-- Archives -----------------------------------------------------------------

roomy :: ArchiveLimits
roomy = ArchiveLimits{archiveMaxBytes = 1_000_000, archiveMaxEntries = 1000}

archiveOf :: [Tar.Entry] -> BL.ByteString
archiveOf = GZip.compress . Tar.write

-- | A path as tar stores it. The library's own check for unsafe paths is
-- on reading, so a test can still write one.
pathOf :: Bool -> FilePath -> Entry.TarPath
pathOf isFolder path = either (error . show) id (Entry.toTarPath isFolder path)

file :: FilePath -> String -> Tar.Entry
file path content = Entry.fileEntry (pathOf False path) (BLC.pack content)

folder :: FilePath -> Tar.Entry
folder path = Entry.directoryEntry (pathOf True path)

link :: FilePath -> FilePath -> Tar.Entry
link path target = Entry.simpleEntry (pathOf False path) (Entry.SymbolicLink (targetOf target))

hardLink :: FilePath -> FilePath -> Tar.Entry
hardLink path target = Entry.simpleEntry (pathOf False path) (Entry.HardLink (targetOf target))

targetOf :: FilePath -> Entry.LinkTarget
targetOf target = fromMaybe (error ("no link target: " <> target)) (Entry.toLinkTarget target)

refusedWith :: Text -> Either Text () -> Bool
refusedWith words' = either (words' `T.isInfixOf`) (const False)

inTemp :: (FilePath -> IO a) -> IO a
inTemp = withSystemTempDirectory "dfreview-archive"
