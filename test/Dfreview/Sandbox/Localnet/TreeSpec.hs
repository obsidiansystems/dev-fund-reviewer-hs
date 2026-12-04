-- | The pins of a LocalNet version: the checksum list of its compose tree
-- and its images by digest. Several examples read the pins that are in this
-- repository.
module Dfreview.Sandbox.Localnet.TreeSpec (spec) where

import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Sandbox.Localnet (Bundle (..), Versions (..), loadVersions)
import Dfreview.Sandbox.Localnet.Tree
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Localnet.Tree" $ do
  it "accepts three numbers as a version and nothing else" $ do
    validVersion "0.9.3" `shouldBe` True
    validVersion "0.9" `shouldBe` False
    validVersion "0.9.3/../x" `shouldBe` False
    validVersion "v0.9.3" `shouldBe` False

  it "reads versions.json of this repository" $ do
    versions <- loadVersions "."
    versionsMainnet versions `shouldSatisfy` validVersion
    Map.keys (versionsPinned versions) `shouldSatisfy` all validVersion
    Map.elems (versionsPinned versions) `shouldSatisfy` all (\bundle -> "https://" `T.isPrefixOf` bundleUrl bundle && T.length (bundleSha256 bundle) == 64)

  it "writes a checksum list in the order and form of the pinned ones" $ do
    -- Each pinned list was made by sha256sum over a sorted `find`. Reading
    -- its entries and writing them again must give the same text.
    versions <- loadVersions "."
    forM_ (Map.keys (versionsPinned versions)) $ \version -> do
      let path = sumsFile (pinsDir ".") version
      pinned <- doesFileExist path
      if pinned
        then do
          text <- TIO.readFile path
          sumsText (reverse (entries text)) `shouldBe` text
        else pure ()

  it "names every image of this repository's pins by digest" $ do
    versions <- loadVersions "."
    forM_ (Map.keys (versionsPinned versions)) $ \version -> do
      let path = imagesFile (pinsDir ".") version
      pinned <- doesFileExist path
      if pinned
        then do
          references <- imageRefs <$> TIO.readFile path
          references `shouldSatisfy` (not . null)
          references `shouldSatisfy` all pinnedByDigest
        else pure ()

  it "hashes the regular files of a tree, at any depth" $
    withSystemTempDirectory "dfreview-tree" $ \dir -> do
      createDirectoryIfMissing True (dir </> "conf" </> "canton")
      TIO.writeFile (dir </> "compose.yaml") "services: {}\n"
      TIO.writeFile (dir </> "conf" </> "canton" </> "app.conf") ""
      sums <- treeSums dir
      sums
        `shouldBe` T.unlines
          [ "fa6ccea1ca4e3a031d9e99f25cc05db803aa9bac642c000ddab14f6d9da54b52  ./compose.yaml"
          , "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855  ./conf/canton/app.conf"
          ]

  it "refuses a tree that differs from the pinned checksum list" $
    withSystemTempDirectory "dfreview-tree" $ \dir -> do
      let pins = dir </> "pins"
          bundles = dir </> "bundles"
      createDirectoryIfMissing True (pins </> "1.2.3")
      createDirectoryIfMissing True (treeDir bundles "1.2.3")
      TIO.writeFile (treeDir bundles "1.2.3" </> "compose.yaml") "services: {}\n"
      TIO.writeFile (imagesFile pins "1.2.3") "services: {}\n"
      good <- treeSums (treeDir bundles "1.2.3")
      TIO.writeFile (sumsFile pins "1.2.3") good
      treeProblem pins bundles "1.2.3" `shouldReturn` Nothing
      TIO.writeFile (treeDir bundles "1.2.3" </> "compose.yaml") "services: {evil: {}}\n"
      problem <- treeProblem pins bundles "1.2.3"
      problem `shouldSatisfy` maybe False (T.isInfixOf "not the pinned one")

-- | The path and digest of each line of a checksum list.
entries :: Text -> [(FilePath, Text)]
entries text =
  [ (T.unpack (T.drop 4 path), digest)
  | line <- T.lines text
  , let (digest, path) = T.breakOn "  ./" line
  ]
