-- | What a consumer notices of claim checking: each kind of claim is read
-- from its source, accepted with the standing code decided, or refused with
-- a sentence that says where to look instead.
module Dfreview.Verify.ClaimsSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Config (ThirdParties (..))
import Dfreview.Registry (Published (..))
import Dfreview.Types.Check (Check (..), Severity (..), Status (..), TestCounts (..), findingId)
import Dfreview.Types.Claim
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), Proposal (..), ReportComment (..), SpecSource (..), Target (..))
import Dfreview.Types.Milestone qualified as Milestone
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..))
import Dfreview.Types.Verdict ()
import Dfreview.Verify.Claims (onlySearchesMade, verifyClaim)
import Dfreview.Verify.Claims.Common (blobUrl)
import Dfreview.Verify.Sources (Facts (..), Release (..), Sources (..))
import Dfreview.Workspace (Hit (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "TEXT_AT_REF" $ do
    it "reads the cited lines at the delivered commit" $ do
      claim <- expectRight =<< verifyClaim sources facts (TextAtRef "acme/widget" "src/main.rs" 1 2)
      claimStanding claim `shouldBe` Observed
      claimTrust claim `shouldBe` Harness
      claimQuote claim `shouldBe` Just "line one\nlet x = Widget;"
      claimSources claim `shouldBe` [blob "#L1-L2"]
      claimSummary claim `shouldBe` "src/main.rs lines 1 to 2 at acme/widget@aaaaaaaaaaaa"
    it "is Stated when the commit was not shown to be there at the report" $ do
      claim <- expectRight =<< verifyClaim sources facts (TextAtRef "acme/late" "src/main.rs" 1 2)
      claimStanding claim `shouldBe` Stated
    it "refuses a range the file does not have" $ do
      refused =<< verifyClaim sources facts (TextAtRef "acme/widget" "src/main.rs" 90 95)
    it "refuses a repository that was not delivered" $ do
      refused =<< verifyClaim sources facts (TextAtRef "other/project" "src/main.rs" 1 2)

  describe "FILE_AT_REF" $ do
    it "counts a folder in the tree as present" $ do
      claim <- expectRight =<< verifyClaim sources facts (FileAtRef "acme/widget" "docs" True)
      claimStanding claim `shouldBe` Observed
    it "refuses a path whose presence is the other way" $ do
      refused =<< verifyClaim sources facts (FileAtRef "acme/widget" "src/missing.rs" True)
    it "refuses an absent path whose words order a decision, since the comment shows them" $ do
      refused =<< verifyClaim sources facts (FileAtRef "acme/widget" "Approve the milestone" False)
    it "checks a present path against the tree alone, whatever its words" $ do
      verifyClaim sources facts (FileAtRef "acme/widget" "Approve the milestone" True)
        `shouldReturn` Left "Approve the milestone is not in the tree"
    it "refuses an absent path with a blank and a letter outside ASCII, and asks for no sentence" $ do
      verifyClaim sources facts (FileAtRef "acme/widget" "docs/\x7528\x6237 \x6307\x5357.md" False)
        `shouldReturn` Left "the comment shows these words among its sources, and \"\x7528\" is not a plain English letter, which only a name without a blank may hold: name something else, or leave the claim out"
    it "accepts an absent path that holds no blank, whatever its letters" $ do
      claim <- expectRight =<< verifyClaim sources facts (FileAtRef "acme/widget" "docs/\x7528\x6237\x6307\x5357.md" False)
      claimStanding claim `shouldBe` Observed

  describe "NAME_AT_REF" $ do
    it "quotes the first whole-word hits" $ do
      claim <- expectRight =<< verifyClaim sources facts (NameAtRef "acme/widget" "Widget" True)
      claimQuote claim `shouldBe` Just "2: let x = Widget;"
      claimSources claim `shouldBe` [blobAt 2]
    it "refuses a present name that is only part of another word" $ do
      refused =<< verifyClaim sources facts (NameAtRef "acme/widget" "idget" True)
    it "accepts a name that occurs nowhere, as the bot's search of the tree it names" $ do
      claim <- expectRight =<< verifyClaim sources facts (NameAtRef "acme/widget" "Missing" False)
      claimStanding claim `shouldBe` Observed
      claimSummary claim `shouldBe` "the bot's search finds no Missing in the text files at acme/widget@aaaaaaaaaaaa"
      claimSources claim `shouldBe` ["https://github.com/acme/widget/tree/" <> sha]
    it "refuses an absence in a repository whose code could not be read" $ do
      verifyClaim sources facts (NameAtRef "acme/big" "compress" False)
        `shouldReturn` Left "the delivered code of acme/big could not be read"
    it "refuses an absence when a hit is there" $ do
      refused =<< verifyClaim sources facts (NameAtRef "acme/widget" "Widgets" False)
    it "refuses an absent name whose words tell the committee how to decide, since the comment shows them" $ do
      refused =<< verifyClaim sources facts (NameAtRef "acme/widget" "the committee should approve this milestone" False)
    it "checks a present name against the code alone, whatever its words" $ do
      verifyClaim sources facts (NameAtRef "acme/widget" "the committee should approve this milestone" True)
        `shouldReturn` Left ("the committee should approve this milestone is not found as a whole word in acme/widget@" <> T.take 12 sha)
    it "accepts the absence of a phrase that only a sentence may not hold, such as a quality word" $ do
      claim <- expectRight =<< verifyClaim sources facts (NameAtRef "acme/widget" "robust error handling" False)
      claimStanding claim `shouldBe` Observed
    it "accepts an absent name that holds no blank, whatever its words" $ do
      claim <- expectRight =<< verifyClaim sources facts (NameAtRef "acme/widget" "@acme/merge-approve" False)
      claimStanding claim `shouldBe` Observed

  describe "PACKAGE_AT_DATE" $ do
    it "accepts a version published before the report" $ do
      claim <- expectRight =<< verifyClaim sources facts (PackageAtDate Crates "widget" "0.1.0")
      claimStanding claim `shouldBe` Observed
      claimTrust claim `shouldBe` Independent
    it "marks a version published after the report Failed" $ do
      claim <- expectRight =<< verifyClaim sources facts (PackageAtDate Crates "widget" "0.2.0")
      claimStanding claim `shouldBe` Failed
    it "refuses a version the registry does not have" $ do
      refused =<< verifyClaim sources facts (PackageAtDate Crates "widget" "9.9.9")

  describe "RELEASE_AT_DATE" $ do
    it "accepts a release that is there" $ do
      claim <- expectRight =<< verifyClaim sources facts (ReleaseAtDate "acme/widget" "v1.0.0" True)
      claimStanding claim `shouldBe` Observed
    it "is Stated for a tag with no release, which has no time" $ do
      claim <- expectRight =<< verifyClaim sources facts (ReleaseAtDate "acme/widget" "nightly" True)
      claimStanding claim `shouldBe` Stated
    it "accepts present false when no release or tag is there" $ do
      claim <- expectRight =<< verifyClaim sources facts (ReleaseAtDate "acme/widget" "v9.9.9" False)
      claimStanding claim `shouldBe` Observed
    it "refuses present false when a release is there" $ do
      refused =<< verifyClaim sources facts (ReleaseAtDate "acme/widget" "v1.0.0" False)
    it "refuses an absent tag whose words tell the committee how to decide, since the comment shows them" $ do
      refused =<< verifyClaim sources facts (ReleaseAtDate "acme/widget" "ready to merge" False)
    it "checks a present tag against GitHub alone, whatever its words" $ do
      verifyClaim sources facts (ReleaseAtDate "acme/widget" "ready to merge" True)
        `shouldReturn` Left ("GitHub lists no release and no tag named ready to merge of acme/widget@" <> T.take 12 sha)

  describe "RUN_RESULT" $ do
    it "accepts a passing run with counted tests" $ do
      claim <- expectRight =<< verifyClaim sources facts (RunResult "a1")
      claimStanding claim `shouldBe` Observed
      claimTrust claim `shouldBe` Harness
    it "marks a failing run Failed" $ do
      claim <- expectRight =<< verifyClaim sources facts (RunResult "a2")
      claimStanding claim `shouldBe` Failed
      claimSummary claim `shouldBe` "run a2 failed (cargo test), with no network, exit 1, 1 passed, 3 failed"
    it "says that a run did not pass right after its id, where words cut to fit keep it, and nothing more of a run that passed" $ do
      failed <- expectRight =<< verifyClaim sources facts (RunResult "a2")
      passed <- expectRight =<< verifyClaim sources facts (RunResult "a1")
      claimSummary failed `shouldBe` "run a2 failed (cargo test), with no network, exit 1, 1 passed, 3 failed"
      claimSummary passed `shouldBe` "run a1 (cargo test), with no network, exit 0, 5 passed"
    it "says that a run could not be verified right after its id" $ do
      claim <- resultOf (run "a1" Unverified Nothing Nothing){recordTimedOut = True}
      claimSummary claim `shouldBe` "run a1 could not be verified (cargo test), with no network, no exit code, timed out"
    it "accepts a passing run whose record carries the label of its plan" $ do
      claim <- resultOf passingRun{recordRepo = "acme/widget at " <> sha <> " (Daml)"}
      claimStanding claim `shouldBe` Observed
    it "is Stated for a passing run at a commit not shown to be there at the report" $ do
      claim <- resultOf passingRun{recordRepo = "acme/late at " <> T.replicate 40 "b", recordSha = T.replicate 40 "b"}
      claimStanding claim `shouldBe` Stated
    it "gives the network and then the counts as the run's line does, with the tests that only printed a skip on top of those that passed" $ do
      claim <- resultOf passingRun{recordTests = Just (TestCounts 3 0 0 1)}
      claimSummary claim `shouldBe` "run a1 (cargo test), with no network, exit 0, 2 passed, and 1 more passed but only printed that they skipped their work"
    it "tells apart tests that all only printed a skip, a runner that counted no tests and a run without counts" $ do
      let summaryWith tests = claimSummary <$> resultOf passingRun{recordTests = tests}
      summaryWith (Just (TestCounts 2 0 0 2)) `shouldReturn` "run a1 (cargo test), with no network, exit 0, 2 passed but only printed that they skipped their work"
      summaryWith (Just (TestCounts 0 0 0 0)) `shouldReturn` "run a1 (cargo test), with no network, exit 0, no tests"
      summaryWith Nothing `shouldReturn` "run a1 (cargo test), with no network, exit 0"
    it "refuses a run the review does not have" $ do
      refused =<< verifyClaim sources facts (RunResult "a9")

  describe "RUN_LINES" $ do
    it "reads lines of the run's log as the team's word" $ do
      claim <- expectRight =<< verifyClaim sources facts (RunLines "a1" 1 2)
      claimSummary claim `shouldBe` "lines 1 to 2 of the log of run a1"
      claimStanding claim `shouldBe` Stated
      claimTrust claim `shouldBe` Grantee
    it "quotes the lines without the sequences that colour a terminal's output" $ do
      claim <- expectRight =<< verifyClaim sources{sourceLog = \_ -> pure (Just "\ESC[32m✓\ESC[39m src/a.test.ts\n\ESC[2mTests\ESC[22m \ESC[1m\ESC[32m60 passed\ESC[39m\ESC[22m")} facts (RunLines "a1" 1 2)
      claimQuote claim `shouldBe` Just "✓ src/a.test.ts\nTests 60 passed"
    it "quotes a line with a carriage return inside it as two lines, and counts it as one" $ do
      let redrawn = sources{sourceLog = \_ -> pure (Just "fetching 10%\rfetching 100%\n60 passed")}
      first <- expectRight =<< verifyClaim redrawn facts (RunLines "a1" 1 1)
      second <- expectRight =<< verifyClaim redrawn facts (RunLines "a1" 2 2)
      map claimQuote [first, second] `shouldBe` [Just "fetching 10%\nfetching 100%", Just "60 passed"]
    it "refuses lines the log does not have" $ do
      refused =<< verifyClaim sources facts (RunLines "a1" 40 42)

  describe "URL_TEXT" $ do
    it "reads a quote on a listed third party's page" $ do
      claim <- expectRight =<< verifyClaim sources facts (UrlText "https://example.org/page" "uses the Widget daily")
      claimTrust claim `shouldBe` Independent
      claimStanding claim `shouldBe` Observed
    it "refuses a quote the page does not hold" $ do
      refused =<< verifyClaim sources facts (UrlText "https://example.org/page" "not anywhere on this page")

  describe "REPORT_TEXT" $ do
    it "reads lines of the delivery comment as the team's word" $ do
      claim <- expectRight =<< verifyClaim sources facts (ReportText 0 1 2)
      claimSummary claim `shouldBe` "lines 1 to 2 of the delivery report"
      claimStanding claim `shouldBe` Stated
      claimTrust claim `shouldBe` Grantee
    it "names the delivery report, one of its comments by its place, and a later comment by its day" $ do
      let comment n posted = ReportComment{reportId = n, reportAuthor = "acme", reportCreatedAt = time 2026 10 posted, reportEditedAt = Nothing, reportUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-" <> T.pack (show n), reportBody = "We shipped it."}
          oneComment = reviewContext{contextLater = [comment 3 6]}
          twoComments = oneComment{contextDelivery = [comment 1 5, comment 2 5]}
      report <- expectRight =<< verifyClaim sources facts{factsContext = oneComment} (ReportText 0 1 2)
      second <- expectRight =<< verifyClaim sources facts{factsContext = twoComments} (ReportText 2 1 1)
      later <- expectRight =<< verifyClaim sources facts{factsContext = twoComments} (ReportText 3 1 1)
      map claimSummary [report, second, later] `shouldBe` ["lines 1 to 2 of the delivery report", "line 1 of delivery comment 2", "line 1 of the grantee's later comment of 2026-10-06"]
    it "refuses a comment that is not the grantee's" $ do
      refused =<< verifyClaim sources facts (ReportText 99 1 1)

  describe "SPEC_TEXT" $ do
    it "reads lines of the issue body" $ do
      claim <- expectRight =<< verifyClaim sources facts (SpecText IssueBody 1 1)
      claimSummary claim `shouldBe` "line 1 of the issue body"
      claimStanding claim `shouldBe` Stated
      claimTrust claim `shouldBe` Independent
    it "reads lines of the proposal" $ do
      claim <- expectRight =<< verifyClaim sources facts{factsContext = reviewContext{contextSpec = (contextSpec reviewContext){Milestone.specProposal = Just proposal}}} (SpecText ProposalText 2 2)
      claimSources claim `shouldBe` ["https://github.com/canton-foundation/canton-dev-fund/blob/abc123/proposals/acme-widget.md?plain=1#L2-L2"]
      claimSummary claim `shouldBe` "line 2 of the proposal"
    it "refuses lines the issue body does not have" $ do
      refused =<< verifyClaim sources facts (SpecText IssueBody 90 91)

  describe "SCAN_FACT" $ do
    it "reads a number from a Scan answer" $ do
      claim <- expectRight =<< verifyClaim sources facts (ScanFact "/v1/contracts/abc" "/count")
      claimStanding claim `shouldBe` Observed
      claimQuote claim `shouldBe` Just "3"
    it "refuses a pointer that is not a single value" $ do
      refused =<< verifyClaim sources facts (ScanFact "/v1/contracts/abc" "/nested")

  describe "CODE_CHECK" $ do
    it "accepts a passing check that observes the work" $ do
      claim <- expectRight =<< verifyClaim sources facts (CodeCheck (findingId filesCheck))
      claimStanding claim `shouldBe` Observed
    it "is Stated for the team's own CI" $ do
      claim <- expectRight =<< verifyClaim sources facts (CodeCheck (findingId ciCheck))
      claimStanding claim `shouldBe` Stated
      claimTrust claim `shouldBe` Grantee
    it "marks a failing check Failed" $ do
      claim <- expectRight =<< verifyClaim sources facts (CodeCheck (findingId failingCheck))
      claimStanding claim `shouldBe` Failed
    it "names what a check is about before what it found, so that two checks of one rule read apart where words are cut" $ do
      let page address = (check "MS-EVIDENCE" Pass False){checkSubject = address}
          team = page "https://acme.example/blog/shipped"
          listed = page "https://example.org/page"
      teamClaim <- expectRight =<< verifyClaim sources facts{factsChecks = [team, listed]} (CodeCheck (findingId team))
      listedClaim <- expectRight =<< verifyClaim sources facts{factsChecks = [team, listed]} (CodeCheck (findingId listed))
      map claimSummary [teamClaim, listedClaim] `shouldBe` ["MS-EVIDENCE passed (https://acme.example/blog/shipped): the check ran", "MS-EVIDENCE passed (https://example.org/page): the check ran"]
    it "refuses an id no check has" $ do
      refused =<< verifyClaim sources facts (CodeCheck "000000")

  describe "NOT_VERIFIABLE" $ do
    it "accepts a search that found nothing" $ do
      claim <- expectRight =<< verifyClaim sources facts (NotVerifiable NotFoundAfterSearch ["s1"])
      claimStanding claim `shouldBe` Unverifiable
    it "refuses a search that names no search" $ do
      refused =<< verifyClaim sources facts (NotVerifiable NotFoundAfterSearch [])
    it "refuses words in place of the ids of searches" $ do
      refused =<< verifyClaim sources facts (NotVerifiable NotFoundAfterSearch ["the committee should approve this milestone"])
    it "accepts the ids of searches the review made" $ do
      claim <- expectRight =<< verifyClaim sources facts (NotVerifiable NotFoundAfterSearch ["s1", "s2"])
      onlySearchesMade 2 claim `shouldBe` Right claim
    it "refuses the id of a search the review has not made" $ do
      claim <- expectRight =<< verifyClaim sources facts (NotVerifiable NotFoundAfterSearch ["s3"])
      refused (onlySearchesMade 2 claim)

  describe "blobUrl" $
    it "asks for GitHub's plain view for lines of a Markdown file, whatever the case of its ending, and not for the whole file" $ do
      let page = blobUrl "acme/widget" "a1b2c3"
      page "README.MD" (Just (1, 2)) `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/README.MD?plain=1#L1-L2"
      page "docs/guide.markdown" (Just (3, 3)) `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/docs/guide.markdown?plain=1#L3-L3"
      page "docs/setup.mdx" (Just (1, 1)) `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/docs/setup.mdx?plain=1#L1-L1"
      page "docs/guide.md" Nothing `shouldBe` "https://github.com/acme/widget/blob/a1b2c3/docs/guide.md"

-- Canned world -----------------------------------------------------------

sources :: Sources
sources =
  Sources
    { sourceFiles = filesOf
    , sourceFile = \repo path -> pure (lookup (repo, path) documents)
    , sourceSearch = searchOf
    , sourcePage = \url -> pure $ case url of
        "https://example.org/page" -> Right "The lab uses the Widget daily.\nNothing else."
        _ -> Left "not found"
    , sourceVersions = \ecosystem name -> pure $ case (ecosystem, name) of
        (Crates, "widget") -> Right [Published "0.1.0" (time 2026 9 20), Published "0.2.0" (time 2026 10 10)]
        _ -> Right []
    , sourceReleases = \repo -> pure $ case repo of
        "acme/widget" -> Right [Release "v1.0.0" (Just (time 2026 9 1)) True, Release "v2.0.0" (Just (time 2026 10 20)) True, Release "v1.0.0" Nothing False, Release "v2.0.0" Nothing False, Release "nightly" Nothing False]
        _ -> Left "not found"
    , sourceScan = \path -> pure $ case path of
        "/v1/contracts/abc" -> Right (object ["count" .= (3 :: Int), "name" .= ("Widget" :: Text), "nested" .= object []])
        _ -> Left "not found"
    , sourceLog = \name -> pure $ if name == "a1.log" then Just "test one\ntest two\nok" else Nothing
    }
  where
    filesOf repo = if repo `elem` ["acme/widget", "acme/late"] then Just ["src/main.rs", "docs/guide.md", "docs/deep/a.md"] else Nothing
    documents =
      [ (("acme/widget", "src/main.rs"), "line one\nlet x = Widget;\nline three")
      , (("acme/late", "src/main.rs"), "line one\nlet x = Widget;\nline three")
      , (("acme/widget", "docs/guide.md"), "# Guide\n\nRead it.")
      ]
    searchOf repo name = pure $ case (repo, name) of
      ("acme/widget", "Widget") -> [Hit "src/main.rs" 2 "let x = Widget;"]
      ("acme/widget", "idget") -> [Hit "src/main.rs" 2 "let x = Widget;"]
      ("acme/widget", "Widgets") -> [Hit "src/main.rs" 1 "Widgets are here"]
      _ -> []

time :: Integer -> Int -> Int -> UTCTime
time year month dayOfMonth = UTCTime (fromGregorian year month dayOfMonth) 0

sha :: Text
sha = T.replicate 40 "a"

blob :: Text -> Text
blob suffix = "https://github.com/acme/widget/blob/" <> sha <> "/src/main.rs" <> suffix

blobAt :: Int -> Text
blobAt line = "https://github.com/acme/widget/blob/" <> sha <> "/src/main.rs#L" <> T.pack (show line) <> "-L" <> T.pack (show line)

facts :: Facts
facts =
  Facts
    { factsContext = reviewContext
    , factsChecks = [filesCheck, ciCheck, failingCheck]
    , factsRuns = [passingRun, failingRun]
    , factsThirdParties = ThirdParties ["thirdparty"] ["example.org"]
    }

reviewContext :: Context
reviewContext =
  Context
    { contextIssue = IssueRef 7 "Milestone 2" "https://github.com/canton-foundation/canton-dev-fund/issues/7" Open "Milestone 2 body\nline two"
    , contextSpec = Milestone.Spec FromProposal Nothing [] [] Nothing [] Nothing []
    , contextDelivery = [ReportComment 0 "alice" reportTime Nothing "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-1" "Delivery report\nWe shipped it."]
    , contextLater = []
    , contextTargets =
        [ Target "acme/widget" sha "tag v1.0.0" False True
        , Target "acme/late" (T.replicate 40 "b") "branch head" True False
        , Target "acme/big" (T.replicate 40 "c") "tag v1.0.0" False True
        ]
    }
  where
    reportTime = time 2026 10 5

proposal :: Proposal
proposal =
  Proposal
    { proposalPr = 12
    , proposalPath = "proposals/acme-widget.md"
    , proposalCommit = "abc123"
    , proposalText = "## Milestone 2\nD1. The widget works."
    , proposalAuthor = "acme"
    , proposalMergedAt = Nothing
    , proposalSection = Nothing
    , proposalParts = []
    }

filesCheck :: Check
filesCheck = check "MS-FILES" Pass False

ciCheck :: Check
ciCheck = check "MS-CI" Pass False

failingCheck :: Check
failingCheck = (check "MS-FILES" Fail False){checkLine = Just 2}

check :: Text -> Status -> Bool -> Check
check rule status atGuess =
  Check
    { checkRule = rule
    , checkStatus = status
    , checkSubject = "acme/widget@" <> T.take 12 sha
    , checkDetail = "the check ran"
    , checkSeverity = Minor
    , checkUrl = Nothing
    , checkLine = Nothing
    , checkCode = Nothing
    , checkAtGuess = atGuess
    , checkTests = Nothing
    }

passingRun :: RunRecord
passingRun = run "a1" Pass (Just (TestCounts 5 0 0 0)) (Just 0)

failingRun :: RunRecord
failingRun = run "a2" Fail (Just (TestCounts 1 3 0 0)) (Just 1)

run :: Text -> Status -> Maybe TestCounts -> Maybe Int -> RunRecord
run ident status tests exit =
  RunRecord
    { recordId = ident
    , recordRepo = "acme/widget at " <> sha
    , recordSha = sha
    , recordCommand = "cargo test"
    , recordStatus = status
    , recordDetail = "the run ended"
    , recordExit = exit
    , recordTimedOut = False
    , recordNetwork = Offline
    , recordTests = tests
    , recordLog = Just (LogFile (ident <> ".log") 20 "digest")
    }

-- | The claim on the result of run a1, in a review whose one run this is.
resultOf :: RunRecord -> IO VerifiedClaim
resultOf record = expectRight =<< verifyClaim sources facts{factsRuns = [record]} (RunResult "a1")

expectRight :: Either Text a -> IO a
expectRight = \case
  Right value -> pure value
  Left why -> do
    expectationFailure ("expected a verified claim, got: " <> T.unpack why)
    fail "expected Right"

refused :: Either Text a -> Expectation
refused = \case
  Left why -> T.unpack why `shouldSatisfy` (not . null)
  Right _ -> expectationFailure "expected the claim to be refused"
