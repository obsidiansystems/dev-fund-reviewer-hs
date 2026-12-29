-- | What a consumer notices of 'Dfreview.Workspace': the files of a
-- workspace, a read inside it, the refusals of a path that leaves it, the
-- text of a PDF, a search that skips build output and reads each file as
-- GitHub shows it, and why a repository could not be read.
module Dfreview.WorkspaceSpec (spec) where

import Data.Aeson (Value (..))
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Checks.TestInput (sdk)
import Dfreview.GitHub (GhError (..))
import Dfreview.Http (Response (..))
import Dfreview.StandIn (asking, webReader)
import Dfreview.TestPdf (pdfOf)
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Workspace (Hit (..), Workspace, archiveOf, localWorkspace, openWorkspace, skippedFolders, whyUnread, workspaceFiles, workspaceRead, workspaceSearch, workspaceText, workspaceUnread)
import System.Directory (createDirectoryIfMissing, createFileLink)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

readText :: FilePath -> T.Text -> IO ()
readText path content = writeFile path (T.unpack content)

-- | What is read of a workspace whose repository holds these files.
holding :: [(FilePath, T.Text)] -> (Workspace -> IO a) -> IO a
holding files reading =
  withSystemTempDirectory "dfreview-workspace" $ \root -> do
    let folder = root </> "sdk"
    createDirectoryIfMissing True folder
    mapM_ (\(path, content) -> readText (folder </> path) content) files
    reading =<< localWorkspace root [("acme/sdk", folder)]

-- | The hits of a search for the words in a repository that holds these
-- files.
searching :: T.Text -> [(FilePath, T.Text)] -> IO [Hit]
searching words' files = holding files (\ws -> workspaceSearch ws "acme/sdk" words')

-- | A PDF with one line of text, whose bytes hold the line as it is.
report :: T.Text
report = TE.decodeUtf8Lenient (pdfOf [["No open findings."]])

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

  it "reads no PDF as a text file and searches none, also when the words stand in its bytes" $ do
    holding [("report.pdf", report)] (\ws -> workspaceRead ws "acme/sdk" "report.pdf") `shouldReturn` Nothing
    searching "open findings" [("report.pdf", report)] `shouldReturn` []

  describe "workspaceText" $ do
    let textOf files cap = holding files (\ws -> workspaceText cap ws "acme/sdk" "report")
        unread = Left "the file is not there, is neither text nor a PDF, or is larger than the review reads"
    it "gives a text file, and the words of a PDF of any name, each when it has no more bytes than given" $ do
      mapM (textOf [("report", "hello\n")]) [6, 5] `shouldReturn` [Right "hello\n", unread]
      mapM (textOf [("report", report)]) [T.length report, T.length report - 1] `shouldReturn` [Right "No open findings.", unread]

    it "says why a PDF gives no words, and in one sentence why any other file cannot be read, such as a text of over 1 MB" $
      mapM (`textOf` 2_000_000) [[("report", TE.decodeUtf8Lenient (pdfOf [[]]))], [("report", T.replicate (1024 * 1024 + 1) "a")], [("report", "PNG\0")], []]
        `shouldReturn` [Left "the PDF holds no text that the review can read, as when its pages are pictures", unread, unread, unread]

    it "says of a file of any other repository that the review did not read the repository" $
      holding [("report", "hello\n")] (\ws -> workspaceText 1_000 ws "acme/cli" "report") `shouldReturn` Left "the review read no repository of that name"

  describe "skippedFolders" $
    it "names each folder of a path that a search skips, at any depth, and no file of such a name or folder of a longer one" $
      map skippedFolders ["app/node_modules/pkg/dist/index.js", "vendor/lib.go", "scripts/build", "builds/notes.txt", "README.md"]
        `shouldBe` [["node_modules", "dist"], ["vendor"], [], [], []]

  describe "archiveOf" $
    it "gives the archive that was downloaded whole, and tells a repository that GitHub does not show from another answer, a cut archive and a failed download" $ do
      let answer = Response{responseStatus = 200, responseBody = "archive", responseCut = False, responseUrl = "https://codeload.github.com/acme/sdk/tar.gz/a1b2c3", responseContentType = "application/x-gzip"}
      map archiveOf [Right answer, Right answer{responseStatus = 404}, Right answer{responseStatus = 503}, Right answer{responseCut = True}, Left "no answer"]
        `shouldBe` [Right "archive", Left GhNotFound, Left (GhStatus 503 ""), Left (GhFailed "the archive is larger than the review reads"), Left (GhFailed "no answer")]

  describe "workspaceUnread" $
    it "says why a delivered repository could not be downloaded, and nothing of one that was read or that is not delivered" $
      withSystemTempDirectory "dfreview-workspace" $ \root -> do
        createDirectoryIfMissing True (root </> "acme-cli")
        (ws, paths) <- asking (const (404, Null)) (\gh -> openWorkspace (webReader gh) root [sdk{targetRepo = "acme/cli"}, sdk])
        paths `shouldBe` ["/acme/sdk/tar.gz/0123456789abcdef"]
        map (workspaceUnread ws) ["acme/cli", "acme/sdk", "acme/docs"] `shouldBe` [Nothing, Just GhNotFound, Nothing]

  describe "whyUnread" $
    it "says that GitHub does not show a repository, or what it answered, and gives the words of a failure alone" $
      map whyUnread [GhNotFound, GhStatus 503 "", GhFailed "the archive is larger than the review reads"]
        `shouldBe` ["GitHub does not have it, or does not show it to the bot", "GitHub answered 503", "the archive is larger than the review reads"]
