-- | How the folder of a run or a session is removed.
module Dfreview.Sandbox.DiskSpec (spec) where

import Dfreview.Sandbox.Disk (removeFolder)
import System.Directory (createDirectoryIfMissing, createDirectoryLink, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec =
  describe "Dfreview.Sandbox.Disk" $
    describe "removeFolder" $
      it "removes a folder with all that is in it, and of a link in it only the link" $
        withSystemTempDirectory "dfreview-disk" $ \dir -> do
          let inside = dir </> "a1" </> "repo"
              outside = dir </> "kept"
          mapM_ (createDirectoryIfMissing True) [inside, outside]
          mapM_ (`writeFile` "text\n") [inside </> "README.md", outside </> "notes.md"]
          createDirectoryLink outside (inside </> "notes")
          removeFolder (dir </> "a1")
          listDirectory dir `shouldReturn` ["kept"]
          listDirectory outside `shouldReturn` ["notes.md"]
