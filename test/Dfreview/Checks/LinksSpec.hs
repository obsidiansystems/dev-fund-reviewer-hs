-- | Tests of reading the addresses a report cites.
module Dfreview.Checks.LinksSpec (spec) where

import Data.Either (isLeft)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Links (Place (..), issueState, notCheckedDetail, placeAddress, pullVerdict)
import Dfreview.Checks.Url (LinkKind (..), classifyLink, linksInto, needsRefNames, splitRef)
import Dfreview.GitHub (PullState (..))
import Dfreview.Types.Check (Status (..))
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
    it "does not split a path that no branch, tag or commit hash starts" $
      splitRef False ["feature", "src", "Main.hs"] ["feature-old"] `shouldSatisfy` isLeft
  describe "needsRefNames" $ do
    it "reads no branches or tags where the address alone ends the ref" $
      map (needsRefNames False) [["main", "README.md"], ["0123456789abcdef0123456789abcdef01234567", "src", "Main.hs"], ["HEAD", "src", "Main.hs"], ["main", "src", "Main.hs"]]
        `shouldBe` [False, False, False, True]
    it "reads them for a folder link of two parts, which the ref may take both" $
      map (needsRefNames True) [["feature", "cli"], ["main"]] `shouldBe` [True, False]
    it "reads none for a path with a \".\" or \"..\" part, which is not split" $
      map (needsRefNames False) [["main", ".", "src", "Main.hs"], ["main", "..", "src", "Main.hs"]] `shouldBe` [False, False]
  describe "placeAddress" $
    it "asks for a path at a ref, or for the ref's commit without one, with every special character escaped" $
      map (placeAddress . Place "acme/tool" "feature/x y") ["docs/Präzision.md", ""]
        `shouldBe` ["repos/acme/tool/contents/docs/Pr%C3%A4zision.md?ref=feature%2Fx%20y", "repos/acme/tool/commits/feature%2Fx%20y"]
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
  describe "issueState" $
    it "says whether a cited issue is open, and when it was closed, after the report was posted where it was" $
      map (uncurry (issueState (onDay 10))) [(True, Nothing), (False, Just (onDay 5)), (False, Just (onDay 15)), (False, Nothing)]
        `shouldBe` ["the issue is open", "the issue was closed on 2026-10-05", "the issue was closed on 2026-10-15, after the report was posted", "the issue is closed; GitHub gives no time for the close"]

classifyLinkSpec :: Spec
classifyLinkSpec = do
  it "reads a repository page" $
    classifyLink "https://github.com/acme/tool"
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
  it "decodes each escape of a file's path once, and keeps a name as written that does not decode to UTF-8" $
    map (classifyLink . ("https://github.com/acme/tool/blob/main/docs/" <>)) ["r%C3%A9sum%C3%A9.md", "a%2520b.md", "%FF.md"]
      `shouldBe` map (LinkBlob "acme/tool" "main" . ("docs/" <>)) ["résumé.md", "a%20b.md", "%FF.md"]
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

-- | Midnight of a day of October 2026.
onDay :: Int -> UTCTime
onDay d = UTCTime (fromGregorian 2026 10 d) 0
