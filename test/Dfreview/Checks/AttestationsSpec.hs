-- | Tests of attestation discovery, of who posted an attestation, and of
-- reading a posted test log.
module Dfreview.Checks.AttestationsSpec (spec) where

import Data.Aeson (Value (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Attestations (Attestation (..), CiRun (..), LinkedRun (..), attestationChecks, commitVerdict, findAttestations, linkedRuns, missingCheck, runVerdict)
import Dfreview.Checks.TestInput (checking, outcome)
import Dfreview.Checks.Trace (ciRunOf, ciRunPath, logCommits, logTests, testIdent)
import Dfreview.GitHub (GhError (..))
import Dfreview.Markdown (Link (..))
import Dfreview.StandIn (issueComment, milestoneIssue, recorded)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "findAttestations" $ do
    it "reads a linked attestation from the account its sentence names" $
      findAttestations
        "Thanks: [attestation from @alice](https://github.com/acme/tool/issues/7#issuecomment-99)."
        [commentLink "https://github.com/acme/tool/issues/7#issuecomment-99"]
        `shouldBe` [Attestation "https://github.com/acme/tool/issues/7#issuecomment-99" "alice" 1]
    it "reads a letter of support under a label" $
      findAttestations
        "Letters of support: [the audit letter](https://github.com/acme/tool/pull/4)"
        [Link "https://github.com/acme/tool/pull/4" "the audit letter @bob" 1]
        `shouldBe` [Attestation "https://github.com/acme/tool/pull/4" "bob" 1]
    it "ignores a sentence with no attestation word" $
      findAttestations
        "We fixed [the bug](https://github.com/acme/tool/issues/7) from @alice."
        [Link "https://github.com/acme/tool/issues/7" "the bug" 1]
        `shouldBe` []
    it "ignores a link that is not a comment or item" $
      findAttestations
        "An attestation from @alice is [here](https://example.com/letter)."
        [commentLink "https://example.com/letter"]
        `shouldBe` []
  describe "attestationChecks" $ do
    -- what the checks say of a report, and the paths they asked for, when
    -- this is GitHub's answer
    let said report targets answer = checking (fmap (map outcome) . attestationChecks) [report] targets (const answer)
        -- the same of a report that gives a comment as reviewer-one's attestation
        attested = said "An attestation from @reviewer-one: [the comment](https://github.com/canton-foundation/canton-dev-fund/issues/12#issuecomment-345)." []
        postedBy author = (200, issueComment (UTCTime (fromGregorian 2026 1 4) 0) 12 345 author "I ran the release on our node.")
        asked = ["/repos/canton-foundation/canton-dev-fund/issues/comments/345"]
    it "passes an attestation whose comment GitHub records as posted by the account the report names, in other letter case" $
      attested (postedBy "Reviewer-One")
        `shouldReturn` ([(Pass, "The comment is by @Reviewer-One, the account the delivery report names.")], asked)
    it "fails an attestation whose comment GitHub records as posted by another account than the report names" $
      attested (postedBy "grantee-one")
        `shouldReturn` ([(Fail, "The delivery report names @reviewer-one, but the comment is by @grantee-one.")], asked)
    it "leaves an attestation unverified when GitHub does not have its comment" $
      attested (404, Null)
        `shouldReturn` ([(Unverified, "the comment could not be read: GitHub does not have it")], asked)
    it "holds an attestation given as an issue to the account that opened it" $ do
      (checks, paths) <- said "An attestation from @grantee-one: [the issue](https://github.com/canton-foundation/canton-dev-fund/issues/12)." [] (200, milestoneIssue (UTCTime (fromGregorian 2026 1 4) 0) 12 "The release runs on our node.")
      map fst checks `shouldBe` [Pass]
      paths `shouldBe` ["/repos/canton-foundation/canton-dev-fund/issues/12"]
    it "reads from GitHub the commit a linked Actions run ran at, and holds a test log that names no commit to it" $ do
      (checks, paths) <- said "The tests pass in [CI](https://github.com/acme/tool/actions/runs/7).\n\n```\ntest result: ok. 2 passed; 0 failed\n```" [delivered] (200, actionsRun)
      checks
        `shouldBe` [ (Pass, "GitHub records that the linked CI run ran at commit 0123456789ab, a delivered commit, and succeeded.")
                   , (Pass, "The posted test log names no commit. The CI run linked beside it ran at commit 0123456789ab, which is a delivered commit.")
                   ]
      paths `shouldBe` ["/repos/acme/tool/actions/runs/7"]
    it "reads the first ten runs that a comment links, each once, and names the commit they share once" $ do
      let ciRun number = "/acme/tool/actions/runs/" <> T.pack (show (number :: Int))
          report = T.unlines (map (("https://github.com" <>) . ciRun) (1 : [1 .. 11])) <> "\n```\ntest result: ok. 2 passed; 0 failed\n```"
      (checks, paths) <- said report [delivered{targetSha = "fedcba9876543210fedcba9876543210fedcba98"}] (200, actionsRun)
      paths `shouldBe` map (("/repos" <>) . ciRun) [1 .. 10]
      drop 10 checks `shouldBe` [(Fail, "The posted test log names no commit. The CI run linked beside it ran at 0123456789ab, which is not a delivered commit.")]
  describe "logCommits" $ do
    it "reads the commit a rebuild names" $
      logCommits "HEAD is now at 1234abc Build the client"
        `shouldBe` ["1234abc"]
    it "reads a checkout and a commit line" $
      logCommits "git checkout deadbeef\ncommit 0123456789abcdef0123456789abcdef01234567"
        `shouldBe` ["deadbeef", "0123456789abcdef0123456789abcdef01234567"]
    it "reads the commit merged, not the merge that GitHub checks out for a pull request" $
      logCommits "HEAD is now at 3f2a1b0 Merge 9c8d7e6f into 1a2b3c4d\nHEAD is now at 5e4f3a2 Merge branch 'main' into work"
        `shouldBe` ["9c8d7e6f", "5e4f3a2"]
    it "reads no commit from a log that names none" $
      logCommits "running 2 tests\ntest result: ok. 2 passed"
        `shouldBe` []
  describe "logTests" $ do
    it "reads cargo's passing tests" $
      logTests cargoLog `shouldBe` ["tests::adds", "tests::subtracts"]
    it "reads Go's passing tests" $
      logTests goLog `shouldBe` ["TestAdd", "TestSub"]
    it "reads pytest's passing tests" $
      logTests pytestLog `shouldBe` ["tests/test_tool.py::test_add", "tests/test_tool.py::test_sub[1]"]
  describe "testIdent" $ do
    it "searches for the test function, not its module path" $
      testIdent "tests::adds" `shouldBe` "adds"
    it "drops pytest's parameters" $
      testIdent "tests/test_tool.py::test_sub[1]" `shouldBe` "test_sub"
    it "keeps a Go test name whole" $
      testIdent "TestAdd" `shouldBe` "TestAdd"
  describe "ciRunOf" $ do
    it "reads a link to an Actions run, or to one of its jobs" $ do
      ciRunOf "https://github.com/acme/tool/actions/runs/123456" `shouldBe` Just ("acme/tool", 123456)
      ciRunOf "https://github.com/acme/tool/actions/runs/123456/job/99?pr=4" `shouldBe` Just ("acme/tool", 123456)
    it "reads nothing from another link" $ do
      ciRunOf "https://github.com/acme/tool/actions/workflows/ci.yml" `shouldBe` Nothing
      ciRunOf "https://example.com/acme/tool/actions/runs/1" `shouldBe` Nothing
  describe "ciRunPath" $
    it "gives GitHub's path for a run from its repository and its number" $
      map (uncurry ciRunPath) [("acme/tool", 123456), ("acme/cli", 7)]
        `shouldBe` ["repos/acme/tool/actions/runs/123456", "repos/acme/cli/actions/runs/7"]
  describe "linkedRuns" $
    it "gives a run that a comment links twice, by one of its jobs or in another letter case, once, with the line that links it first" $
      linkedRuns "See [CI](https://github.com/acme/tool/actions/runs/7).\n\nhttps://github.com/acme/tool/actions/runs/8 and https://github.com/Acme/Tool/actions/runs/7/job/99"
        `shouldBe` [LinkedRun "acme/tool" 7 1, LinkedRun "acme/tool" 8 3]
  describe "runVerdict" $ do
    let verdict = checkStatus . runVerdict Map.empty [delivered] [] (LinkedRun "acme/tool" 7 3)
    it "passes a run that GitHub records at a delivered commit and as a success" $
      verdict (Right CiRun{ciHeadSha = targetSha delivered, ciConclusion = Just "success"}) `shouldBe` Pass
    it "fails a run at another commit" $
      verdict (Right CiRun{ciHeadSha = "ffffffffffffffffffffffffffffffffffffffff", ciConclusion = Just "success"}) `shouldBe` Fail
    it "fails a run at the delivered commit that did not succeed" $
      verdict (Right CiRun{ciHeadSha = targetSha delivered, ciConclusion = Just "failure"}) `shouldBe` Fail
    it "leaves a run that cannot be read unverified" $
      verdict (Left GhNotFound) `shouldBe` Unverified
    it "is about the address of the run, which its line in the comment shows, and gives the line of the report that links it" $ do
      let about = runVerdict Map.empty [delivered] [] (LinkedRun "acme/tool" 7 3) (Left GhNotFound)
      (checkSubject about, checkLine about) `shouldBe` ("https://github.com/acme/tool/actions/runs/7", Just 3)
    it "leaves a run unverified when no delivered commit is known" $
      checkStatus (runVerdict Map.empty [] [] (LinkedRun "acme/tool" 7 3) (Right CiRun{ciHeadSha = targetSha delivered, ciConclusion = Just "success"}))
        `shouldBe` Unverified
    it "leaves a run unverified when the delivered commit of its own repository is not known" $ do
      let elsewhere repo = checkStatus (runVerdict Map.empty [delivered] ["Acme/cli"] (LinkedRun repo 7 3) (Right CiRun{ciHeadSha = "ffffffffffffffffffffffffffffffffffffffff", ciConclusion = Just "success"}))
      elsewhere "acme/cli" `shouldBe` Unverified
      elsewhere "acme/tool" `shouldBe` Fail
  describe "commitVerdict" $ do
    let verdict named runCommits = checkStatus (commitVerdict Map.empty 5 [delivered] [] named runCommits)
    it "holds a log that names no commit to the commit of the CI run linked beside it" $ do
      verdict [] [targetSha delivered] `shouldBe` Pass
      verdict [] ["ffffffffffffffffffffffffffffffffffffffff"] `shouldBe` Fail
    it "takes the commit the log names before any run's" $
      verdict ["ffffffff"] [targetSha delivered] `shouldBe` Fail
    it "leaves a log with no commit and no linked run unverified" $
      verdict [] [] `shouldBe` Unverified
    it "leaves a log unverified when no delivered commit is known" $
      checkStatus (commitVerdict Map.empty 5 [] [] [targetSha delivered] []) `shouldBe` Unverified
    it "leaves a log at another commit unverified while the delivered commit of a repository is not known" $
      checkStatus (commitVerdict Map.empty 5 [delivered] ["acme/cli"] ["ffffffff"] []) `shouldBe` Unverified
  describe "missingCheck" $
    it "leaves tests unverified, not undefined, while a delivered tree could not be read" $
      map checkStatus (missingCheck Map.empty 5 ["acme/cli"] ["test_pay"]) `shouldBe` [Unverified]

commentLink :: Text -> Link
commentLink url = Link url "attestation from @alice" 1

delivered :: Target
delivered =
  Target
    { targetRepo = "acme/tool"
    , targetSha = "0123456789abcdef0123456789abcdef01234567"
    , targetHow = "tag v1.0.0 named in the report"
    , targetGuessed = False
    , targetBeforeReport = True
    }

-- | GitHub's answer for Actions run 7 of acme/tool, which succeeded at the
-- delivered commit.
actionsRun :: Value
actionsRun =
  recorded "{\"id\": 7, \"name\": \"CI\", \"head_branch\": \"main\", \"head_sha\": \"0123456789abcdef0123456789abcdef01234567\", \"status\": \"completed\", \"conclusion\": \"success\"}"

cargoLog :: Text
cargoLog =
  "running 2 tests\n\
  \test tests::adds ... ok\n\
  \test tests::subtracts ... ok\n\
  \\n\
  \test result: ok. 2 passed; 0 failed\n"

goLog :: Text
goLog =
  "ok  \texample.com/tool\t0.002s\n\
  \--- PASS: TestAdd (0.00s)\n\
  \--- PASS: TestSub (0.00s)\n"

pytestLog :: Text
pytestLog =
  "tests/test_tool.py::test_add PASSED\n\
  \tests/test_tool.py::test_sub[1] PASSED\n"
