-- | Tests of attestation discovery, of who posted an attestation, and of
-- reading a posted test log.
module Dfreview.Checks.AttestationsSpec (spec) where

import Data.Aeson (Value (..), toJSON)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Attestations (Attestation (..), CiRun (..), LinkedRun (..), attestationChecks, commitVerdict, findAttestations, linkedRuns, missingCheck, runVerdict, runVerdicts)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.TestInput (checking, checkingCode, outcome)
import Dfreview.Checks.Trace (ciRunOf, ciRunPath, definedBy, logCommits, logTests, testIdent, testSource)
import Dfreview.GitHub (GhError (..))
import Dfreview.Markdown (Link (..))
import Dfreview.StandIn (Call (..), commentAddress, issueAddress, issueAnswers, issueComment, issuesPath, milestoneIssue, proposalPull, recorded)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (NamedCommit (..), Target (..))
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
    it "ignores an attestation that names no account" $
      findAttestations
        "The auditors sent an [attestation](https://github.com/acme/tool/issues/7#issuecomment-99)."
        [Link "https://github.com/acme/tool/issues/7#issuecomment-99" "attestation" 1]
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
        postedBy author = (200, issueComment dayBefore 12 345 author "I ran the release on our node.")
        asked = ["/repos/canton-foundation/canton-dev-fund/issues/comments/345"]
        -- the same, with these grantees, of a report that gives this address as this account's attestation
        attesting grantees login url =
          checking (\input -> map outcome <$> attestationChecks input{inputGrantees = grantees}) ["An attestation from @" <> login <> ": [the comment](" <> url <> ")."] []
        issue = issuesPath <> "12"
        firstComments = issue <> "/comments?per_page=100&page=1"
    it "passes an attestation whose comment GitHub records as posted by the account the report names, in other letter case" $
      attested (postedBy "Reviewer-One")
        `shouldReturn` ([(Pass, "The comment is by @Reviewer-One, the account the delivery report names.")], asked)
    it "fails an attestation whose comment GitHub records as posted by another account than the report names" $
      attested (postedBy "grantee-one")
        `shouldReturn` ([(Fail, "The delivery report names @reviewer-one, but the comment is by @grantee-one.")], asked)
    it "leaves an attestation unverified when GitHub does not have its comment" $
      attested (404, Null)
        `shouldReturn` ([(Unverified, "the linked comment or thread could not be read: GitHub does not have it")], asked)
    it "leaves an attestation by one of the grantee's own accounts unverified, also one that opened the linked issue or commented there" $ do
      let ofGrantee = attesting ["grantee-one", "Grantee-Two"]
          thread = issueAnswers dayBefore 12 "" [issueComment dayBefore 12 1 "grantee-two" ""]
      ofGrantee "grantee-two" (commentAddress 12 345) (const (postedBy "grantee-two"))
        `shouldReturn` ([(Unverified, "The comment is by @grantee-two, the account the delivery report names, but that account is one of the grantee's own.")], asked)
      ofGrantee "grantee-one" (issueAddress 12) thread
        `shouldReturn` ([(Unverified, "The linked thread was opened by @grantee-one, the account the delivery report names, but that account is one of the grantee's own.")], [issue])
      ofGrantee "grantee-two" (issueAddress 12) thread
        `shouldReturn` ([(Unverified, "A comment in the linked thread is by @grantee-two, the account the delivery report names, but that account is one of the grantee's own.")], [issue, firstComments])
    it "holds an attestation given as an issue to the account that opened it, or else to those that commented there" $ do
      let attestedBy login commenters = attesting [] login (issueAddress 12) (issueAnswers dayBefore 12 "" [issueComment dayBefore 12 ident author "" | (ident, author) <- zip [1 ..] commenters])
      attestedBy "Grantee-One" [] `shouldReturn` ([(Pass, "The linked thread was opened by @grantee-one, the account the delivery report names.")], [issue])
      attestedBy "reviewer-one" ["reviewer-two", "Reviewer-One"]
        `shouldReturn` ([(Pass, "A comment in the linked thread is by @Reviewer-One, the account the delivery report names.")], [issue, firstComments])
      attestedBy "reviewer-one" ["reviewer-two"]
        `shouldReturn` ([(Unverified, "The delivery report names @reviewer-one, but the linked thread was opened by @grantee-one, and no comment by @reviewer-one was found in it.")], [issue, firstComments])
    it "leaves an attestation given as an issue unverified when the issue, or the comments of one that another account opened, could not be read" $ do
      attesting [] "reviewer-one" (issueAddress 12) (const (404, Null))
        `shouldReturn` ([(Unverified, "the linked comment or thread could not be read: GitHub does not have it")], [issue])
      attesting [] "reviewer-one" (issueAddress 12) (\call -> if callPath call == issue then (200, milestoneIssue dayBefore 12 "") else (500, Null))
        `shouldReturn` ([(Unverified, "the linked comment or thread could not be read: GitHub answered 500")], [issue, firstComments])
    it "reads a comment on a line of a pull request by its own id, and a whole pull request as an issue" $ do
      let pull = "https://github.com/acme/widget/pull/60"
          answers call = case callPath call of
            "/repos/acme/widget/pulls/60" -> (200, proposalPull 60 [])
            "/repos/acme/widget/pulls/comments/123" -> (200, issueComment dayBefore 60 123 "reviewer-two" "")
            "/repos/acme/widget/issues/60/comments?per_page=100&page=1" -> (200, toJSON [issueComment dayBefore 60 124 "reviewer-one" ""])
            _ -> (404, Null)
      mapM (\end -> attesting [] "reviewer-one" (pull <> end) answers) ["#discussion_r123", "/files#r123"]
        `shouldReturn` replicate 2 ([(Fail, "The delivery report names @reviewer-one, but the comment is by @reviewer-two.")], ["/repos/acme/widget/pulls/comments/123"])
      attesting [] "reviewer-one" pull answers
        `shouldReturn` ([(Pass, "A comment in the linked thread is by @reviewer-one, the account the delivery report names.")], ["/repos/acme/widget/pulls/60", "/repos/acme/widget/issues/60/comments?per_page=100&page=1"])
    it "reads from GitHub the commit a linked Actions run ran at, holds a test log that names no commit to it, and says that the log names no test" $ do
      (checks, paths) <- said "The tests pass in [CI](https://github.com/acme/tool/actions/runs/7).\n\n```\ntest result: ok. 2 passed; 0 failed\n```" [delivered] (200, actionsRun)
      checks
        `shouldBe` [ (Pass, "GitHub records that the linked CI run ran at commit 0123456789ab, a delivered commit, and succeeded.")
                   , (Pass, "The posted test log names no commit. The CI run linked beside it ran at commit 0123456789ab, which is a delivered commit.")
                   , (Unverified, "No test name could be read in the posted test log.")
                   ]
      paths `shouldBe` ["/repos/acme/tool/actions/runs/7"]
    it "reads the first ten runs that a comment links, each once, and names the commit they share once" $ do
      let ciRun number = "/acme/tool/actions/runs/" <> T.pack (show (number :: Int))
          report = T.unlines (map (("https://github.com" <>) . ciRun) (1 : [1 .. 11])) <> "\n```\ntest result: ok. 2 passed; 0 failed\n```"
      (checks, paths) <- said report [delivered{targetSha = "fedcba9876543210fedcba9876543210fedcba98"}] (200, actionsRun)
      paths `shouldBe` map (("/repos" <>) . ciRun) [1 .. 10]
      drop 10 checks
        `shouldBe` [ (Fail, "The posted test log names no commit. The CI run linked beside it ran at 0123456789ab, which is not a delivered commit.")
                   , (Unverified, "No test name could be read in the posted test log.")
                   ]
    it "leaves a linked run at another commit to a person when a later comment of the report links a run of its repository that passed" $ do
      let ciRun number = "https://github.com/acme/tool/actions/runs/" <> number
          atOther = recorded "{\"head_sha\": \"ffffffffffffffffffffffffffffffffffffffff\", \"conclusion\": \"success\"}"
          answers call = (200, if callPath call == "/repos/acme/tool/actions/runs/7" then actionsRun else atOther)
      (checks, _) <- checking (fmap (map outcome) . attestationChecks) ["Our CI is at " <> ciRun "6", "Our CI is now at " <> ciRun "7"] [delivered] answers
      checks
        `shouldBe` [ (Unverified, "GitHub records that the linked CI run ran at commit ffffffffffff, which is not a delivered commit. Another linked run of the repository succeeded at one.")
                   , (Pass, "GitHub records that the linked CI run ran at commit 0123456789ab, a delivered commit, and succeeded.")
                   ]
    it "looks for each test that a posted log lists, or for the function of a generated case, as a whole word in every Rust and Python file and every Go test file, also beside a log that lists none" $ do
      let cargo = ["test tests::add::case_1 ... ok", "test tests::pays ... ok"]
          others = ["--- PASS: TestAdd (0.00s)", "--- PASS: TestPlan (0.00s)", "tests/test_pay.py::test_pay PASSED"]
          tool = (delivered, [("CHANGELOG.rst", "TestAdd"), ("internal/build/plan.go", "// see TestAdd"), ("internal/build/plan_test.go", "func TestPlan(t *testing.T) {}"), ("src/lib.rs", "fn add(x: u8) {}\nfn pays_twice() {}")])
          cli = (delivered{targetRepo = "acme/cli"}, [("tests/test_pay.py", "def test_pay():")])
      ofTests attestationChecks [cargo, others, ["test result: ok. 2 passed; 0 failed"]] [tool, cli]
        `shouldReturn` [ (Fail, "The test log names tests that the delivered code does not define: tests::pays.")
                       , (Fail, "The test log names tests that the delivered code does not define: TestAdd.")
                       , (Unverified, "No test name could be read in the posted test log.")
                       ]
    it "looks up the first 50 tests of a posted log, says how many it lists when there are more, and names the first eight that the code does not define" $ do
      let names = ["Test" <> T.pack (show n) | n <- [1 .. 51 :: Int]]
          listed count defined = ofTests attestationChecks [["--- PASS: " <> name <> " (0.00s)" | name <- take count names]] [(delivered, [("tool_test.go", T.unlines (take defined names))])]
          onlyFirst = (Unverified, "The test log lists 51 tests, and only the first 50 were looked up in the delivered code.")
      listed 50 50 `shouldReturn` []
      listed 51 50 `shouldReturn` [onlyFirst]
      listed 51 49 `shouldReturn` [(Fail, "The test log names tests that the delivered code does not define: Test50."), onlyFirst]
      listed 10 1 `shouldReturn` [(Fail, "The test log names tests that the delivered code does not define: Test2, Test3, Test4, Test5, Test6, Test7, Test8, Test9 and 1 more.")]
    it "leaves a test that the code read does not define unverified while the code of a repository is not known, and says nothing of a log's tests while no delivered commit is known" $ do
      let logs = [["--- PASS: TestAdd (0.00s)"]]
      ofTests (\input -> attestationChecks input{inputUnresolved = ["acme/cli"]}) logs [(delivered, [])]
        `shouldReturn` [(Unverified, "The test log names tests that the delivered code that was read does not define: TestAdd; the review did not read all the delivered code of acme/cli.")]
      ofTests attestationChecks logs [] `shouldReturn` []
    it "leaves a test unverified while files that may define it could not be read, and names their repository once" $
      ofTests attestationChecks [["test tests::pays ... ok"]] [(delivered, [("src/lib.rs", "fn pays() {}\0"), ("src/pay.rs", "\0")])]
        `shouldReturn` [(Unverified, "The test log names tests that the delivered code that was read does not define: tests::pays; the review did not read all the delivered code of acme/tool.")]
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
    it "drops pytest's parameters, also one with two colons in it" $
      map testIdent ["tests/test_tool.py::test_sub[1]", "tests/test_tool.py::test_sub[fe80::1]"] `shouldBe` ["test_sub", "test_sub"]
    it "keeps a Go test name whole" $
      testIdent "TestAdd" `shouldBe` "TestAdd"
  describe "definedBy" $
    it "takes for a generated case the function it comes from too, and for another test, also in a module named like a case, its name alone" $
      map definedBy ["tests::add::case_1", "tests::add::case_01_zero", "tests::case_1::pays"]
        `shouldBe` [["case_1", "fn add"], ["case_01_zero", "fn add"], ["pays"]]
  describe "testSource" $
    it "takes any Rust or Python file and a Go file named as a test, but no other Go file, no test in another language and no document whose ending only starts like a Rust file's" $
      map testSource ["src/lib.rs", "src/pay.py", "pay_test.go", "pay.go", "src/pay.test.ts", "docs/notes.rst"]
        `shouldBe` [True, True, True, False, False, False]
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
        -- what the check says of a run at this commit that ended so
        said targets unresolved sha how = outcome (runVerdict Map.empty targets unresolved (LinkedRun "acme/tool" 7 3) (Right CiRun{ciHeadSha = sha, ciConclusion = how}))
    it "passes a run that GitHub records at a delivered commit and as a success" $
      verdict (Right CiRun{ciHeadSha = targetSha delivered, ciConclusion = Just "success"}) `shouldBe` Pass
    it "fails a run at another commit" $
      verdict (Right CiRun{ciHeadSha = "ffffffffffffffffffffffffffffffffffffffff", ciConclusion = Just "success"}) `shouldBe` Fail
    it "fails a run at the delivered commit that did not succeed" $
      verdict (Right CiRun{ciHeadSha = targetSha delivered, ciConclusion = Just "failure"}) `shouldBe` Fail
    it "says at which commit a run ran and why it does not pass, and leaves one at the delivered commit that has not finished unverified" $ do
      let other = "ffffffffffffffffffffffffffffffffffffffff"
      [said [delivered] [] (targetSha delivered) Nothing, said [delivered] [] (targetSha delivered) (Just "timed_out"), said [delivered] [] other Nothing, said [delivered] ["acme/tool"] other Nothing, said [] [] other Nothing]
        `shouldBe` [ (Unverified, "GitHub records that the linked CI run ran at commit 0123456789ab, a delivered commit, but it has not finished.")
                   , (Fail, "GitHub records that the linked CI run ran at commit 0123456789ab, a delivered commit, but it ended as \"timed_out\".")
                   , (Fail, "GitHub records that the linked CI run ran at commit ffffffffffff, which is not a delivered commit.")
                   , (Unverified, "GitHub records that the linked CI run ran at commit ffffffffffff, and the delivered commit of acme/tool is not known.")
                   , (Unverified, "GitHub records that the linked CI run ran at commit ffffffffffff, and no delivered commit is known.")
                   ]
    it "leaves a run at another version that the report names unverified, by the report's words for it, and says how it ended" $
      map (said [delivered{targetAlsoNamed = [earlier]}] [] (namedSha earlier)) [Just "success", Just "failure", Nothing]
        `shouldBe` [ (Unverified, "GitHub records that the linked CI run ran at release v1.1.0, which the delivery report names beside the delivered version, and succeeded.")
                   , (Unverified, "GitHub records that the linked CI run ran at release v1.1.0, which the delivery report names beside the delivered version, but it ended as \"failure\".")
                   , (Unverified, "GitHub records that the linked CI run ran at release v1.1.0, which the delivery report names beside the delivered version, but it has not finished.")
                   ]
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
  describe "runVerdicts" $ do
    let ran repo sha how = (LinkedRun repo 7 3, Right CiRun{ciHeadSha = sha, ciConclusion = Just how})
        atOther repo = ran repo "ffffffffffffffffffffffffffffffffffffffff" "success"
        atDelivered = ran "acme/tool" (targetSha delivered)
        verdicts = runVerdicts Map.empty [delivered] []
    it "leaves a run at another commit to a person when another run of its repository passed, and says so" $
      map outcome (take 1 (verdicts [atOther "Acme/tool", atDelivered "success"]))
        `shouldBe` [(Unverified, "GitHub records that the linked CI run ran at commit ffffffffffff, which is not a delivered commit. Another linked run of the repository succeeded at one.")]
    it "fails a run at another commit when only a run of another repository passed, or none did" $ do
      map checkStatus (verdicts [atOther "acme/cli", atDelivered "success"]) `shouldBe` [Fail, Pass]
      map checkStatus (verdicts [atOther "acme/tool", atDelivered "failure"]) `shouldBe` [Fail, Fail]
    it "keeps, although another run passed, the verdict on a run at the delivered commit that did not succeed and the words on one at another version that the report names" $ do
      map checkStatus (verdicts [atDelivered "failure", atDelivered "success"]) `shouldBe` [Fail, Pass]
      map outcome (take 1 (runVerdicts Map.empty [delivered{targetAlsoNamed = [earlier]}] [] [ran "acme/tool" (namedSha earlier) "success", atDelivered "success"]))
        `shouldBe` [(Unverified, "GitHub records that the linked CI run ran at release v1.1.0, which the delivery report names beside the delivered version, and succeeded.")]
  describe "commitVerdict" $ do
    let verdict named runCommits = checkStatus (commitVerdict Map.empty 5 [delivered] [] named runCommits)
    it "holds a log that names no commit to the commit of the CI run linked beside it" $ do
      verdict [] [targetSha delivered] `shouldBe` Pass
      verdict [] ["ffffffffffffffffffffffffffffffffffffffff"] `shouldBe` Fail
    it "takes the commit the log names before any run's" $
      verdict ["ffffffff"] [targetSha delivered] `shouldBe` Fail
    it "leaves a log at another version that the report names unverified by the report's words for it, whether the log gives the commit, short, or the CI run linked beside it, also while the delivered commit of a repository is not known" $ do
      let said unresolved named runCommits = outcome (commitVerdict Map.empty 5 [delivered{targetAlsoNamed = [earlier]}] unresolved named runCommits)
      [said [] [T.take 7 (namedSha earlier)] [], said ["acme/cli"] [] ["dddddddddddddddddddddddddddddddddddddddd", namedSha earlier]]
        `shouldBe` [ (Unverified, "The test log names release v1.1.0, which the delivery report names beside the delivered version.")
                   , (Unverified, "The posted test log names no commit. The CI run linked beside it ran at release v1.1.0, which the delivery report names beside the delivered version.")
                   ]
    it "leaves a log with no commit and no linked run unverified" $
      verdict [] [] `shouldBe` Unverified
    it "leaves a log unverified when no delivered commit is known" $
      checkStatus (commitVerdict Map.empty 5 [] [] [targetSha delivered] []) `shouldBe` Unverified
    it "leaves a log at another commit unverified while the delivered commit of a repository is not known" $
      checkStatus (commitVerdict Map.empty 5 [delivered] ["acme/cli"] ["ffffffff"] []) `shouldBe` Unverified
  describe "missingCheck" $
    it "leaves tests unverified, not undefined, while a delivered tree could not be read" $
      map checkStatus (missingCheck Map.empty 5 ["acme/cli"] ["test_pay"]) `shouldBe` [Unverified]

-- | A release that the report names beside the delivered commit.
earlier :: NamedCommit
earlier = NamedCommit{namedSha = "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee", namedHow = "release v1.1.0"}

-- | What these checks say of the tests that the posted logs of a report list,
-- each log given by its lines, when this code is delivered.
ofTests :: (CheckInput -> IO [Check]) -> [[Text]] -> [(Target, [(FilePath, Text)])] -> IO [(Status, Text)]
ofTests checks logs code = do
  (found, _) <- checkingCode checks [T.intercalate "\n" ["```\n" <> T.unlines rows <> "```\n" | rows <- logs]] code (const (404, Null))
  pure [outcome c | c <- found, checkSubject c /= "Test log"]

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
    , targetAlsoNamed = []
    }

-- | The day before the report, on which these issues and comments were posted.
dayBefore :: UTCTime
dayBefore = UTCTime (fromGregorian 2026 1 4) 0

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
