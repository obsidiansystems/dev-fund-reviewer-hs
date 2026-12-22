-- | Tests of reading the addresses a report cites.
module Dfreview.Checks.LinksSpec (spec) where

import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Links (webFindings)
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.GitHub (newGitHub)
import Dfreview.Http (Response (..), newHttp)
import Dfreview.Markdown (Link (..))
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), SpecSource (..))
import Dfreview.Types.Milestone qualified as Milestone
import Dfreview.Workspace (localWorkspace)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "classifyLink" classifyLinkSpec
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
  it "reads a file at a ref, with its path" $
    classifyLink "https://github.com/acme/tool/blob/main/src/Main.hs"
      `shouldBe` LinkBlob "acme/tool" "main" "src/Main.hs"
  it "reads a folder at a ref" $
    classifyLink "https://github.com/acme/tool/tree/v1.0.0/docs"
      `shouldBe` LinkTree "acme/tool" "v1.0.0" "docs"
  it "reads a commit" $
    classifyLink "https://github.com/acme/tool/commit/abc1234"
      `shouldBe` LinkCommit "acme/tool" "abc1234"
  it "reads a release tag" $
    classifyLink "https://github.com/acme/tool/releases/tag/v1.2.0"
      `shouldBe` LinkRelease "acme/tool" "v1.2.0"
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
      , inputContext = Context (IssueRef 7 "Milestone 2" "https://github.com/canton-foundation/canton-dev-fund/issues/7" Open "") (Milestone.Spec FromProposal Nothing [] [] Nothing [] Nothing []) [] [] []
      , inputWorkspace = workspace
      , inputGrantees = []
      , inputUnresolved = []
      }
