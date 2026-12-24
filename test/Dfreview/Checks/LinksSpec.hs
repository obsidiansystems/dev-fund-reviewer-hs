-- | Tests of reading the addresses a report cites.
module Dfreview.Checks.LinksSpec (spec) where

import Control.Monad (forM_)
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Links (Place (..), issueState, linkChecks, notCheckedDetail, placeAddress, pullCode, pullVerdict, webFindings, wholeRepository)
import Dfreview.Checks.Url (LinkKind (..), classifyLink, linksInto, needsRefNames, splitRef)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.Config.Rules (check)
import Dfreview.GitHub (PullState (..), newGitHub)
import Dfreview.Http (Response (..), newHttp)
import Dfreview.Markdown (Link (..))
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), ReportComment (..), SpecSource (..), Target (..))
import Dfreview.Types.Milestone qualified as Milestone
import Dfreview.Workspace (localWorkspace)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

spec :: Spec
spec = do
  describe "classifyLink" classifyLinkSpec
  describe "linksInto" $
    it "takes the links into a repository, its name in any letter case, and no others" $
      linksInto "acme/tool" ["https://github.com/Acme/Tool/issues/7", "https://github.com/acme/cli", "https://acme.example/tool"]
        `shouldBe` ["https://github.com/Acme/Tool/issues/7"]
  describe "splitRef" $ do
    it "ends a ref that holds a slash where the repository's branch ends" $
      splitRef True ["review", "issue-554-regressions"] ["review/issue-554-regressions"]
        `shouldBe` Right ("review/issue-554-regressions", "")
    it "takes a short commit hash for the ref when no branch or tag starts the path" $
      splitRef False ["0a1b2c3", "src", "Main.hs"] [] `shouldBe` Right ("0a1b2c3", "src/Main.hs")
    it "takes HEAD for the ref without a branch of that name" $
      splitRef False ["HEAD", "src", "Main.hs"] [] `shouldBe` Right ("HEAD", "src/Main.hs")
    it "leaves a file link's last part to the path, though a branch ends there" $
      splitRef False ["docs", "guide"] ["docs/guide"] `shouldBe` Right ("docs", "guide")
    it "does not split a path that more than one branch or tag starts" $
      splitRef False ["release", "v1", "docs", "guide.md"] ["release", "release/v1"] `shouldSatisfy` isLeft
    it "does not split a path with a \"..\" part, whatever branch starts it" $
      splitRef False ["main", "..", "src", "Main.hs"] ["main"] `shouldSatisfy` isLeft
    it "does not split a path that no branch, tag or commit hash starts, and gives that as the reason" $
      splitRef False ["feature", "src", "Main.hs"] ["feature-old"]
        `shouldBe` Left "where the link's ref ends is not known: no branch or tag of the repository starts the link's path, and it does not start with a commit hash"
  describe "needsRefNames" $ do
    it "reads no branches or tags where the address alone ends the ref" $
      map (needsRefNames False) [["main", "README.md"], ["0123456789abcdef0123456789abcdef01234567", "src", "Main.hs"], ["HEAD", "src", "Main.hs"], ["main", "src", "Main.hs"]]
        `shouldBe` [False, False, False, True]
    it "reads them for a folder link of two parts, since the ref may take both, and for no shorter one" $
      map (needsRefNames True) [["feature", "cli"], ["main"], []] `shouldBe` [True, False, False]
    it "reads none for a path with a \".\" or \"..\" part, which is not split" $
      map (needsRefNames False) [["main", ".", "src", "Main.hs"], ["main", "..", "src", "Main.hs"]] `shouldBe` [False, False]
  describe "placeAddress" $
    it "asks for a path at a ref, or for the ref's commit without one, with every special character escaped" $
      map (placeAddress . Place "acme/tool" "feature/x+y") ["docs/Präzision.md", ""]
        `shouldBe` ["repos/acme/tool/contents/docs/Pr%C3%A4zision.md?ref=feature%2Fx%2By", "repos/acme/tool/commits/feature%2Fx%2By"]
  describe "wholeRepository" $
    it "marks the check of a repository that GitHub shows, and leaves any other check as it is" $ do
      let shown = check Map.empty "MS-EVIDENCE" Pass "https://github.com/acme/tool/tree/release/1.2" "link opens"
          private = shown{checkStatus = Unverified, checkCode = Just MaybePrivate}
      map wholeRepository [shown, private] `shouldBe` [shown{checkCode = Just WholeRepository}, private]

  describe "linkChecks" $
    it "looks up a link into the delivered code in its files, leaves a link it cannot read unverified, and checks no page of the Fund's own repository" $
      withSystemTempDirectory "dfreview-links" $ \folder -> do
        createDirectoryIfMissing True (folder </> "docs")
        writeFile (folder </> "README.md") ""
        writeFile (folder </> "docs" </> "guide.md") ""
        let expected =
              [ ("https://github.com/acme/tool/blob/main/README.md", [Pass])
              , ("https://github.com/acme/tool/tree/HEAD/docs", [Pass])
              , ("https://github.com/acme/tool/blob/main/SETUP.md", [Fail])
              , ("https://github.com/acme/tool/blob/main/../README.md", [Unverified])
              , ("https://127.0.0.1/status", [Unverified])
              , ("https://github.com/canton-foundation/canton-dev-fund/wiki", [])
              ]
        checks <- linkChecks =<< inputOf folder (map fst expected)
        [(url, [checkStatus c | c <- checks, checkSubject c == url]) | (url, _) <- expected] `shouldBe` expected
  describe "notCheckedDetail" $
    it "says whether the read limit, the time for links or both left links out" $ do
      notCheckedDetail 3 0 `shouldBe` "3 links of the delivery report were not checked, past the read limit."
      notCheckedDetail 0 1 `shouldBe` "1 link of the delivery report was not checked, past the ten minutes the links are given."
      notCheckedDetail 3 2 `shouldBe` "5 links of the delivery report were not checked, past the read limit or the ten minutes the links are given."
  describe "pullVerdict" $ do
    let verdictOn = pullVerdict (onDay 10)
        fixedIn = verdictOn "Fixed in [#60](https://github.com/acme/tool/pull/60)."
    it "fails a pull request closed without merging before the report was posted, though its line calls it merged" $
      fst (verdictOn "Merged in [#60](https://github.com/acme/tool/pull/60)." PullClosed (Just (onDay 5))) `shouldBe` Fail
    it "passes one merged after the report was posted, and says when" $
      fixedIn PullMerged (Just (onDay 15))
        `shouldBe` (Pass, "the pull request is merged, on 2026-10-15, after the report was posted")
    it "passes one merged by the time the report was posted, or at a time GitHub does not give" $
      map (fixedIn PullMerged) [Just (onDay 10), Nothing]
        `shouldBe` replicate 2 (Pass, "the pull request is merged")
    it "says of an open one that it is not merged yet" $
      fixedIn PullOpen Nothing `shouldBe` (Unverified, "not merged yet")
    it "does not fail one closed after the report was posted, which was open then" $
      fst (verdictOn "Two fixes are open: [#60](https://github.com/acme/tool/pull/60)." PullClosed (Just (onDay 15))) `shouldBe` Unverified
    it "does not fail one closed without merging when GitHub gives no time for the close" $
      fst (fixedIn PullClosed Nothing) `shouldBe` Unverified
    it "passes one closed without merging where its line says so" $
      fst (verdictOn "On [#60](https://github.com/acme/tool/pull/60) the maintainers asked for another source. That PR was closed unmerged." PullClosed (Just (onDay 5)))
        `shouldBe` Pass
    it "reads each word for a close without merging in any letter case, and only as a whole word" $
      map (\word -> fst (verdictOn ("[#60](https://github.com/acme/tool/pull/60) is " <> word <> ".") PullClosed (Just (onDay 10)))) ["Closed", "unmerged", "NOT MERGED", "superseded", "declined", "rejected", "abandoned", "disclosed"]
        `shouldBe` replicate 7 Pass <> [Fail]
  describe "pullCode" $
    it "tells one closed without merging and one merged after the day of the report, and says nothing of one merged later on that day or of any other" $
      map (uncurry (pullCode (onDay 10))) [(PullClosed, Just (onDay 5)), (PullMerged, Just (onDay 11)), (PullMerged, Just (onDay 10){utctDayTime = 72000}), (PullMerged, Nothing), (PullOpen, Nothing)]
        `shouldBe` [Just ClosedUnmerged, Just MergedAfterReport, Nothing, Nothing, Nothing]
  describe "issueState" $
    it "says whether a cited issue is open, and when it was closed, after the report was posted where it was" $
      map (uncurry (issueState (onDay 10))) [(True, Nothing), (False, Just (onDay 5)), (False, Just (onDay 10)), (False, Just (onDay 15)), (False, Nothing)]
        `shouldBe` ["the issue is open", "the issue was closed on 2026-10-05", "the issue was closed on 2026-10-10", "the issue was closed on 2026-10-15, after the report was posted", "the issue is closed; GitHub gives no time for the close"]
  describe "webFindings" $ do
    let link = Link "https://example.org/moved" "the page" 1
        moved = Response{responseStatus = 200, responseBody = "", responseCut = False, responseUrl = "https://elsewhere.example/page", responseContentType = "text/html"}
    it "gives the check the address that answered after redirects, and keeps the cited one as its subject" $ do
      input <- checkInput
      [(checkSubject c, checkUrl c) | c <- webFindings input link (Right moved)]
        `shouldBe` [("https://example.org/moved", Just "https://elsewhere.example/page")]
    it "passes a page that opens, fails one that is gone and leaves any other unverified, each at the address that answered" $ do
      input <- checkInput
      forM_ [(200, Pass, Nothing), (401, Unverified, Just SignIn), (403, Unverified, Just SignIn), (404, Fail, Just Absent), (410, Fail, Just Absent), (500, Unverified, Nothing)] $ \(status, verdict, code) ->
        [(status, checkStatus c, checkCode c, checkUrl c) | c <- webFindings input link (Right moved{responseStatus = status})]
          `shouldBe` [(status, verdict, code, Just "https://elsewhere.example/page")]
    it "leaves a page that could not be read unverified, at the address the report cites" $ do
      input <- checkInput
      [(checkStatus c, checkDetail c, checkUrl c) | c <- webFindings input link (Left "the connection timed out")]
        `shouldBe` [(Unverified, "the connection timed out", Just "https://example.org/moved")]

classifyLinkSpec :: Spec
classifyLinkSpec = do
  it "reads a repository page" $
    classifyLink "https://github.com/acme/tool"
      `shouldBe` LinkRepo "acme/tool"
  it "reads a GitHub address whose host is written with capitals, with www. or without" $ do
    classifyLink "https://GitHub.com/acme/tool"
      `shouldBe` LinkRepo "acme/tool"
    classifyLink "https://www.GitHub.com/acme/tool"
      `shouldBe` LinkRepo "acme/tool"
  it "reads a GitHub address whose owner or name holds an escaped slash as a web page" $ do
    classifyLink "https://github.com/acme%2Ftool/widget/pull/7"
      `shouldBe` LinkWeb
    classifyLink "https://github.com/acme/tool%2Fwidget/issues/comments/99"
      `shouldBe` LinkWeb
  it "reads a clone address, which ends in .git, as the repository's page" $
    classifyLink "https://github.com/acme/tool.git"
      `shouldBe` LinkRepo "acme/tool"
  it "reads a file at a ref, with its path" $
    classifyLink "https://github.com/acme/tool/blob/main/src/Main.hs"
      `shouldBe` LinkBlob "acme/tool" "main" "src/Main.hs"
  it "reads the host without case" $
    classifyLink "https://GitHub.com/acme/tool/blob/main/src/Main.hs"
      `shouldBe` LinkBlob "acme/tool" "main" "src/Main.hs"
  it "reads a folder at a ref" $
    classifyLink "https://github.com/acme/tool/tree/v1.0.0/docs"
      `shouldBe` LinkTree "acme/tool" "v1.0.0" "docs"
  it "reads a file's path without the query, its escapes decoded" $
    classifyLink "https://github.com/acme/tool/blob/main/docs/My%20Guide.md?plain=1#L10"
      `shouldBe` LinkBlob "acme/tool" "main" "docs/My Guide.md"
  it "decodes each escape of a file's path once, and keeps as written a + and a name that does not decode to UTF-8" $
    map (classifyLink . ("https://github.com/acme/tool/blob/main/docs/" <>)) ["r%C3%A9sum%C3%A9.md", "a%2520b.md", "c++.md", "%FF.md"]
      `shouldBe` map (LinkBlob "acme/tool" "main" . ("docs/" <>)) ["résumé.md", "a%20b.md", "c++.md", "%FF.md"]
  it "reads a file link with no path and a folder link with no ref as pages of the repository" $
    map classifyLink ["https://github.com/acme/tool/blob/main", "https://github.com/acme/tool/tree"]
      `shouldBe` [LinkPage "acme/tool", LinkPage "acme/tool"]
  it "reads a commit" $
    classifyLink "https://github.com/acme/tool/commit/abc1234"
      `shouldBe` LinkCommit "acme/tool" "abc1234"
  it "reads a release tag" $
    classifyLink "https://github.com/acme/tool/releases/tag/v1.2.0"
      `shouldBe` LinkRelease "acme/tool" "v1.2.0"
  it "reads a release tag that holds a slash whole, escaped or not" $
    map classifyLink ["https://github.com/acme/tool/releases/tag/cli/v1.2.0", "https://github.com/acme/tool/releases/tag/cli%2Fv1.2.0"]
      `shouldBe` replicate 2 (LinkRelease "acme/tool" "cli/v1.2.0")
  it "reads a page of GitHub or of a package registry without its query" $
    map classifyLink ["https://github.com/acme/tool?tab=readme-ov-file", "https://github.com/acme/tool/pull/60?diff=split", "https://www.npmjs.com/package/left-pad?activeTab=versions"]
      `shouldBe` [LinkRepo "acme/tool", LinkPull "acme/tool" 60, LinkNpm "left-pad"]
  it "reads a pull request" $
    classifyLink "https://github.com/acme/tool/pull/17"
      `shouldBe` LinkPull "acme/tool" 17
  it "reads an issue" $
    classifyLink "https://github.com/acme/tool/issues/3"
      `shouldBe` LinkIssue "acme/tool" 3
  it "reads an issue comment by its fragment" $
    classifyLink "https://github.com/acme/tool/issues/3#issuecomment-99"
      `shouldBe` LinkIssueComment "acme/tool" 99
  it "reads an actions run" $
    classifyLink "https://github.com/acme/tool/actions/runs/12345"
      `shouldBe` LinkActionRun "acme/tool" 12345
  it "reads another page of a repository as that page, not as the repository" $
    map classifyLink ["https://github.com/acme/tool/wiki/Setup", "https://github.com/acme/tool/compare/v1.0.0...v1.1.0"]
      `shouldBe` [LinkPage "acme/tool", LinkPage "acme/tool"]
  it "skips a file attached to a comment, whose address names no repository" $
    classifyLink "https://github.com/user-attachments/assets/0f1e2d3c-4b5a-4c6d-8e7f-0a1b2c3d4e5f"
      `shouldBe` LinkSkip "a file attached to a GitHub comment"
  it "reads a scoped npm page with its version" $
    classifyLink "https://www.npmjs.com/package/@acme/tool/v/1.2.3"
      `shouldBe` LinkNpm "@acme/tool"
  it "reads an unscoped npm page" $
    classifyLink "https://www.npmjs.com/package/left-pad"
      `shouldBe` LinkNpm "left-pad"
  it "reads a crate page" $
    classifyLink "https://crates.io/crates/serde"
      `shouldBe` LinkCrates "serde"
  it "reads a PyPI project page" $
    classifyLink "https://pypi.org/project/requests"
      `shouldBe` LinkPypi "requests"
  it "leaves other addresses as web pages" $
    classifyLink "https://example.com/report"
      `shouldBe` LinkWeb
  it "skips a mailto link" $
    classifyLink "mailto:someone@example.com"
      `shouldBe` LinkSkip "a mailto link"
  it "skips an anchor into the same page" $
    classifyLink "#the-delivery"
      `shouldBe` LinkSkip "an anchor into the same page"
  it "reads a comment on the Fund's own issue, where attestations are often posted" $
    classifyLink "https://github.com/canton-foundation/canton-dev-fund/issues/12#issuecomment-345"
      `shouldBe` LinkIssueComment "canton-foundation/canton-dev-fund" 345

-- | What the checks are given: no rules, limits of zero, no report and no
-- delivered code.
checkInput :: IO CheckInput
checkInput = do
  gitHub <- newGitHub
  http <- newHttp 1000
  workspace <- localWorkspace "." []
  pure
    CheckInput
      { inputRules = Map.empty
      , inputLimits = ReadLimits 0 0 0
      , inputGitHub = gitHub
      , inputHttp = http
      , inputContext = Context (IssueRef 7 "Milestone 2" "https://github.com/canton-foundation/canton-dev-fund/issues/7" Open "") (Milestone.Spec FromProposal Nothing [] [] Nothing [] Nothing []) [] [] [] []
      , inputWorkspace = workspace
      , inputGrantees = []
      , inputUnresolved = []
      }

-- | What the checks are given when acme/tool is delivered, its files in a
-- folder, and the delivery report links these addresses. A read of GitHub
-- or of the web fails here, which leaves its link unverified.
inputOf :: FilePath -> [Text] -> IO CheckInput
inputOf folder cited = do
  workspace <- localWorkspace folder [("acme/tool", folder)]
  pure
    CheckInput
      { inputRules = Map.empty
      , inputLimits = ReadLimits{readLinksPerReport = 80, readReposPerReport = 3, readBodyBytes = 1000}
      , inputGitHub = error "no link of this report is looked up on GitHub"
      , inputHttp = error "no link of this report is opened"
      , inputContext =
          Context
            { contextIssue = error "linkChecks does not read contextIssue"
            , contextSpec = error "linkChecks does not read contextSpec"
            , contextDelivery = [ReportComment{reportId = 0, reportAuthor = "acme", reportCreatedAt = onDay 10, reportEditedAt = Nothing, reportUrl = "", reportBody = T.unlines cited}]
            , contextLater = []
            , contextOthers = []
            , contextTargets = [Target{targetRepo = "acme/tool", targetSha = "0123456789abcdef0123456789abcdef01234567", targetHow = "", targetGuessed = False, targetBeforeReport = True}]
            }
      , inputWorkspace = workspace
      , inputGrantees = ["acme"]
      , inputUnresolved = []
      }

-- | Midnight of a day of October 2026.
onDay :: Int -> UTCTime
onDay d = UTCTime (fromGregorian 2026 10 d) 0
