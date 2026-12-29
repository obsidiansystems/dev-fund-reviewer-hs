-- | Shared pieces of claim checking. They decide which delivered commit a
-- claim names, the address that opens a file, how many lines a claim
-- reads, which run shows that the code builds, where a quote is on a page,
-- which value a pointer names and which path a file claim checks.
module Dfreview.Verify.Claims.CommonSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Canned (noSources)
import Dfreview.Config (ThirdParties (..))
import Dfreview.Host.QueueSpec (logFile, run)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), Spec (..), SpecSource (..), Target (..))
import Dfreview.Types.Sandbox (RunRecord (..))
import Dfreview.Types.TestMilestone (openProposal)
import Dfreview.Verify.Claims.Common (blobUrl, buildCommand, fileLinesWords, hasLog, jsonPointer, lineSlice, normalizePath, ownPath, proposalUrl, quoteSpan, quoteText, shownSource, targetOf, treePath, wholeWordHits)
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Dfreview.Workspace (Hit (..))
import Test.Hspec hiding (Spec)
import Test.Hspec qualified as H

spec :: H.Spec
spec = do
  describe "targetOf" $ do
    it "finds the delivered commit of a repository named in other letter case" $
      targetRepo <$> targetOf facts "Acme/Widget" `shouldBe` Just "acme/widget"

    it "finds the delivered commit of a repository the report wrote with capitals" $
      targetRepo <$> targetOf facts{factsContext = (factsContext facts){contextTargets = [Target "Acme/Widget" "abc123" "tag v1.0.0" False True []]}} "acme/widget" `shouldBe` Just "Acme/Widget"

  describe "blobUrl" $ do
    it "escapes in the path every character that ends an address or a line, and keeps the slashes" $ do
      blobUrl "acme/widget" "abc123" "docs/C# notes/what next?.txt" (Just (3, 4))
        `shouldBe` "https://github.com/acme/widget/blob/abc123/docs/C%23%20notes/what%20next%3F.txt#L3-L4"
      blobUrl "acme/widget" "abc123" "tests/a\n# b>.ts" Nothing
        `shouldBe` "https://github.com/acme/widget/blob/abc123/tests/a%0A%23%20b%3E.ts"

    it "asks for GitHub's plain view for lines of a file it renders, whatever the case of its ending, and not for the whole file" $ do
      let address = blobUrl "acme/widget" "a1b2c3"
      address "README.MD" (Just (1, 2)) `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/README.MD?plain=1#L1-L2"
      address "docs/guide.markdown" (Just (3, 3)) `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/docs/guide.markdown?plain=1#L3-L3"
      address "docs/setup.mdx" (Just (1, 1)) `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/docs/setup.mdx?plain=1#L1-L1"
      address "README.rst" (Just (1, 2)) `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/README.rst?plain=1#L1-L2"
      address "src/lib.rs" (Just (1, 2)) `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/src/lib.rs#L1-L2"
      address "docs/guide.md" Nothing `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/docs/guide.md"

    it "leads to the whole of a PDF, whose lines GitHub does not show" $
      map (blobUrl "acme/widget" "a1b2c3" "docs/audit.pdf") [Just (3, 4), Nothing]
        `shouldBe` replicate 2 "https://github.com/acme/widget/blob/a1b2c3/docs/audit.pdf"

  describe "proposalUrl" $
    it "is GitHub's page of the proposal's file, or of its lines when a range is given" $
      map (proposalUrl openProposal) [Nothing, Just (40, 72)]
        `shouldBe` map ("https://github.com/canton-foundation/canton-dev-fund/blob/abc123/proposals/acme.md" <>) ["", "?plain=1#L40-L72"]

  describe "lineSlice" $ do
    it "reads 60 lines, and refuses more even when the text has them" $ do
      lineSlice 1 60 (T.replicate 61 "line\n") `shouldBe` Right (T.intercalate "\n" (replicate 60 "line"))
      lineSlice 1 61 (T.replicate 61 "line\n") `shouldBe` Left "a claim reads at most 60 lines: cite a shorter range"

    it "refuses a range that starts before line 1 or ends before it starts" $ do
      lineSlice 0 1 "one\ntwo" `shouldBe` Left "lines 0-1 are not a range that starts at 1"
      lineSlice 2 1 "one\ntwo" `shouldBe` Left "lines 2-1 are not a range that starts at 1"

  describe "fileLinesWords" $
    it "names a line or a range of lines, those of a PDF as lines of its text" $
      [fileLinesWords path from 4 | path <- ["src/lib.rs", "docs/audit.pdf"], from <- [4, 3]]
        `shouldBe` ["line 4", "lines 3 to 4", "line 4 of its text", "lines 3 to 4 of its text"]

  describe "quoteText" $
    it "gives no quote for blank text, and cuts a quote at 1,500 characters" $ do
      quoteText " \n " `shouldBe` Nothing
      quoteText (T.replicate 1501 "a") `shouldBe` Just (T.replicate 1500 "a")

  describe "hasLog" $
    it "holds for a run whose log was kept, also for one that reached its time limit, and not for one without a log" $
      map hasLog [run (Just logFile), (run (Just logFile)){recordExit = Just 124, recordTimedOut = True}, run Nothing]
        `shouldBe` [True, True, False]

  describe "wholeWordHits" $ do
    it "reads a dot in the name as a dot, not as any character" $
      wholeWordHits "Widget.new" [Hit "src/main.rs" 4 "Widget_new()"] `shouldBe` []

    it "finds a name only as a whole word, in any letter case" $ do
      wholeWordHits "Widget" [Hit "src/main.rs" 1 text | text <- ["Widgets are here", "Widget_new()", "my_Widget", "Widget2"]] `shouldBe` []
      wholeWordHits "widget" [Hit "src/main.rs" 2 "let x = Widget;"] `shouldBe` [Hit "src/main.rs" 2 "let x = Widget;"]

  describe "buildCommand" $ do
    it "counts cargo build and the npm build script that the model asks for" $ do
      buildCommand "cargo build --offline --workspace" `shouldBe` True
      buildCommand "npm run 'build'" `shouldBe` True

    it "counts the pnpm build script that corepack runs, with its name quoted" $
      buildCommand "corepack pnpm run 'build'" `shouldBe` True

    it "counts a Daml build in a package folder" $
      buildCommand "cd 'contracts' && dpm build" `shouldBe` True

    it "counts a Daml build that runs the tests after it" $
      buildCommand "dpm build && dpm test" `shouldBe` True

    it "counts the review's own build and tests of a Cabal project" $
      buildCommand "cabal build all; cabal test all" `shouldBe` True

    it "counts a build that first exports a variable, or several" $ do
      buildCommand "export CI=1 && cargo build --offline" `shouldBe` True
      buildCommand "export A=\"$B\" && export C=\"$D\" && cd 'contracts' && dpm build" `shouldBe` True

    it "does not count cargo test or dpm test as a build" $ do
      buildCommand "cargo test --offline --workspace -- --show-output" `shouldBe` False
      buildCommand "dpm test" `shouldBe` False

  describe "quoteSpan" $ do
    it "finds a quote across a line break and keeps the page's own spacing" $
      quoteSpan "uses the Widget every day" page `shouldBe` Just "uses the Widget\n  every day"

    it "does not find a quote whose letters differ in case" $
      quoteSpan "uses the widget every day" page `shouldBe` Nothing

    it "finds a quote that ends with a space" $
      quoteSpan "uses the Widget every day " page `shouldBe` Just "uses the Widget\n  every day"

    it "finds no quote that is only white space" $
      quoteSpan (T.replicate 12 " ") page `shouldBe` Nothing

  describe "jsonPointer" $ do
    it "reads an item of a list by its index, counted from 0" $
      jsonPointer "/scans/1/svName" scans `shouldBe` Just (String "sv-2")

    it "names nothing past the end of a list, with a word in place of an index, or with a key that is not there" $ do
      jsonPointer "/scans/2/svName" scans `shouldBe` Nothing
      jsonPointer "/scans/first/svName" scans `shouldBe` Nothing
      jsonPointer "/validators" scans `shouldBe` Nothing

    it "names the whole answer with an empty pointer" $
      jsonPointer "" scans `shouldBe` Just scans

    it "names nothing with a pointer that does not start with a slash" $
      jsonPointer "xscans" scans `shouldBe` Nothing

    it "names nothing below a string" $
      jsonPointer "/scans/0/svName/x" scans `shouldBe` Nothing

    it "reads ~1 in a key as a slash, then ~0 as a tilde" $ do
      jsonPointer "/a~1b" (object ["a/b" .= True]) `shouldBe` Just (Bool True)
      jsonPointer "/~01" (object ["~1" .= True]) `shouldBe` Just (Bool True)

  describe "normalizePath" $ do
    it "reads a path as the tree lists it, without any leading ./ or a trailing slash" $ do
      normalizePath "./docs/" `shouldBe` Just "docs"
      normalizePath "././docs" `shouldBe` Just "docs"

    it "names nothing for the root, for an absolute path or for a path that steps back up" $ do
      normalizePath "" `shouldBe` Nothing
      normalizePath "./" `shouldBe` Nothing
      normalizePath "." `shouldBe` Nothing
      normalizePath "../README.md" `shouldBe` Nothing
      normalizePath "docs/../../README.md" `shouldBe` Nothing
      normalizePath "/README.md" `shouldBe` Nothing

  describe "ownPath" $
    it "finds a file or folder by its path as a reader sees it, the one of that very path first" $ do
      let files = ["docs/\x2699\xFE0F.md", "docs/\x2699.md", "src/a\x200B/main.rs"]
      map (ownPath files) ["docs/\x2699.md", "src/a", "src/a/main.rs", "src/b"]
        `shouldBe` [Just "docs/\x2699.md", Just "src/a\x200B", Just "src/a\x200B/main.rs", Nothing]

  describe "treePath" $
    it "keeps a path that nothing in the tree looks like, and any path when the code was not read" $ do
      let tree = noSources{sourceFiles = const (Just ["src/a\x200B/main.rs"])}
      map (treePath tree "acme/widget") ["src/a/main.rs", "src/b.rs"] `shouldBe` ["src/a\x200B/main.rs", "src/b.rs"]
      treePath noSources "acme/widget" "src/b.rs" `shouldBe` "src/b.rs"

  describe "shownSource" $
    it "gives a Markdown file without what GitHub hides, any other file whole, and why one cannot be read" $ do
      let sources = noSources{sourceFile = \_ path -> pure (if path == "gone.md" then Left "not found" else Right "The widget <!-- x --> works.\n")}
      mapM (shownSource sources "acme/widget") ["README.md", "run.sh", "gone.md"]
        `shouldReturn` [Right "The widget  works.\n", Right "The widget <!-- x --> works.\n", Left "not found"]

-- A review whose only delivered repository is acme/widget.
facts :: Facts
facts =
  Facts
    { factsContext =
        Context
          { contextIssue = IssueRef{issueRefNumber = 7, issueRefTitle = "Milestone 2", issueRefUrl = "https://example.org", issueRefState = Open, issueRefBody = ""}
          , contextSpec = Spec{specSource = FromProposal, specMilestone = Nothing, specCriteria = [], specNotJudged = [], specProposal = Nothing, specChampionLines = [], specOrganization = Nothing, specNotes = []}
          , contextDelivery = []
          , contextLater = []
          , contextEarlier = []
          , contextOthers = []
          , contextTargets = [Target{targetRepo = "acme/widget", targetSha = "abc123", targetHow = "tag v1.0.0", targetGuessed = False, targetBeforeReport = True, targetAlsoNamed = []}]
          }
    , factsChecks = []
    , factsRuns = []
    , factsThirdParties = ThirdParties{thirdPartyOwners = [], thirdPartyHosts = [], thirdPartyEveryPath = []}
    }

-- A plain-text page whose lines are wrapped by hand.
page :: Text
page = "Release notes\nThe payments team uses the Widget\n  every day."

scans :: Value
scans = object ["scans" .= [object ["svName" .= ("sv-1" :: Text)], object ["svName" .= ("sv-2" :: Text)]]]
