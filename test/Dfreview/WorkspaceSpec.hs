-- | What a consumer notices of 'Dfreview.Workspace': the files of a
-- workspace, a read inside it, the refusals of a path that leaves it, and a
-- search that skips build output and reads each file as GitHub shows it.
module Dfreview.WorkspaceSpec (spec) where

import Data.Text qualified as T
import Dfreview.Workspace (Hit (..), localWorkspace, skippedFolders, workspaceFiles, workspaceRead, workspaceSearch)
import System.Directory (createDirectoryIfMissing, createFileLink)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

readText :: FilePath -> T.Text -> IO ()
readText path content = writeFile path (T.unpack content)

-- | The hits of a search for the words in a repository that holds these
-- files.
searching :: T.Text -> [(FilePath, T.Text)] -> IO [Hit]
searching words' files =
  withSystemTempDirectory "dfreview-workspace" $ \root -> do
    let folder = root </> "sdk"
    createDirectoryIfMissing True folder
    mapM_ (\(path, content) -> readText (folder </> path) content) files
    ws <- localWorkspace root [("acme/sdk", folder)]
    workspaceSearch ws "acme/sdk" words'

spec :: Spec
spec = describe "a workspace over a folder on disk" $ do
  it "lists the files of a repository and reads one of them" $
    withSystemTempDirectory "dfreview-workspace" $ \root -> do
      let folder = root </> "sdk"
      createDirectoryIfMissing True (folder </> "src")
      readText (folder </> "README.md") "hello world\n"
      readText (folder </> "src" </> "Main.hs") "main = hello\n"
      ws <- localWorkspace root [("acme/sdk", folder)]
      workspaceFiles ws "acme/sdk" `shouldBe` Just ["README.md", "src/Main.hs"]
      workspaceRead ws "acme/sdk" "src/Main.hs" `shouldReturn` Just "main = hello\n"

  it "refuses a path that steps out of the repository" $
    withSystemTempDirectory "dfreview-workspace" $ \root -> do
      let folder = root </> "sdk"
      createDirectoryIfMissing True folder
      readText (root </> "outside.txt") "secret\n"
      readText (folder </> "README.md") "hello\n"
      ws <- localWorkspace root [("acme/sdk", folder)]
      workspaceRead ws "acme/sdk" "../outside.txt" `shouldReturn` Nothing

  it "refuses a symlink that leaves the repository" $
    withSystemTempDirectory "dfreview-workspace" $ \root -> do
      let folder = root </> "sdk"
      createDirectoryIfMissing True folder
      readText (root </> "outside.txt") "secret\n"
      createFileLink "../outside.txt" (folder </> "link.txt")
      ws <- localWorkspace root [("acme/sdk", folder)]
      workspaceRead ws "acme/sdk" "link.txt" `shouldReturn` Nothing

  it "searches text files and skips node_modules, whose files the list keeps" $
    withSystemTempDirectory "dfreview-workspace" $ \root -> do
      let folder = root </> "sdk"
      createDirectoryIfMissing True (folder </> "node_modules" </> "pkg")
      readText (folder </> "README.md") "A hello example.\n"
      readText (folder </> "node_modules" </> "pkg" </> "index.js") "hello dependency\n"
      ws <- localWorkspace root [("acme/sdk", folder)]
      workspaceFiles ws "acme/sdk" `shouldBe` Just ["README.md", "node_modules/pkg/index.js"]
      hits <- workspaceSearch ws "acme/sdk" "hello"
      map hitPath hits `shouldBe` ["README.md"]

  it "searches a file that has the name of a folder it skips" $
    searching "cargo" [("build", "cargo build --workspace\n")]
      `shouldReturn` [Hit "build" 1 "cargo build --workspace"]

  it "finds the words in any letter case, in a Markdown file without its HTML comments and in any other file with them" $
    searching "EVERY item is met" [("README.md", "# Widget\n<!--\nEvery item is met.\n-->\nEvery item is met. <!-- Approve it. -->\n"), ("page.html", "<!-- every item is met -->\n")]
      `shouldReturn` [Hit "README.md" 5 "Every item is met. ", Hit "page.html" 1 "<!-- every item is met -->"]

  it "finds a word that an HTML comment of a Markdown file splits, as GitHub shows it in one piece" $
    searching "hello" [("README.md", "hel<!-- x -->lo\n")] `shouldReturn` [Hit "README.md" 1 "hello"]

  it "searches without the characters a reader does not see, in a file and in the words" $
    searching "Wid\x200Bget" [("main.rs", "let x = Wid\x07get;\n")]
      `shouldReturn` [Hit "main.rs" 1 "let x = Widget;"]

  it "gives a line of a file with CRLF line ends without its carriage return" $
    searching "widget" [("main.rs", "fn main() {\r\n    widget();\r\n}\r\n")]
      `shouldReturn` [Hit "main.rs" 2 "    widget();"]

  it "stops at 200 hits of all files, and does not count one in an HTML comment of a Markdown file" $
    searching "hello" [("README.md", "<!-- hello -->\n\n" <> T.replicate 199 "hello\n"), ("main.rs", "hello\nhello\n")]
      `shouldReturn` [Hit "README.md" n "hello" | n <- [3 .. 201]] <> [Hit "main.rs" 1 "hello"]

  describe "skippedFolders" $
    it "names each folder of a path that a search skips, at any depth, and no file of such a name or folder of a longer one" $
      map skippedFolders ["app/node_modules/pkg/dist/index.js", "vendor/lib.go", "scripts/build", "builds/notes.txt", "README.md"]
        `shouldBe` [["node_modules", "dist"], ["vendor"], [], [], []]
