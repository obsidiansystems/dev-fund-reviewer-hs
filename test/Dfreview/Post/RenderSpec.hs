-- | What a reader of the posted comment sees: the criteria, the evidence
-- ask, the gates, the runs, the counts and the footer, with the text a
-- submission or the model wrote shown safely.
module Dfreview.Post.RenderSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Config (disclaimer)
import Dfreview.Evidence.Checklist (Checklist (..))
import Dfreview.Job.Checks (deliveryCheck)
import Dfreview.Markdown (Link (..), links)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Policy (allowedLinks, checkPublish, linkProblems)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render
import Dfreview.Post.Render.Notices (notices)
import Dfreview.Post.Render.Sources (confirmedUrls, numberedSources, sourceWords)
import Dfreview.State (withState)
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , EvidenceArtifact (..)
  , Spend
  , StaticAnalysisArtifact (..)
  , noSpend
  )
import Dfreview.Types.Check (Check (..), Status (..), TestCounts (..))
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), ItemState (..))
import Dfreview.Types.Gate (GateResult (..), Level (..))
import Dfreview.Types.Milestone
  ( Context (..)
  , Criterion (..)
  , CriterionKind (..)
  , IssueRef (..)
  , IssueState (..)
  , ReportComment (..)
  , Spec (..)
  , SpecSource (..)
  )
import Dfreview.Types.Milestone qualified as Milestone
import Dfreview.Types.People (noTagging)
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..), Trigger (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..), SandboxResult (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Refutation (..), Verdict (..))
import Dfreview.Types.Writes (BoardOutcome (..), StartArtifact (..))
import Dfreview.Write.Check (checkComment)
import Test.Hspec
import Test.Hspec qualified as H

at :: UTCTime
at = UTCTime (fromGregorian 2026 1 1) 0

criterion :: Text -> Text -> Criterion
criterion ident text = Criterion{criterionId = ident, criterionKind = Acceptance, criterionText = text, criterionLine = 1}

issueRef :: IssueState -> IssueRef
issueRef state = IssueRef{issueRefNumber = 12, issueRefTitle = "Milestone 1", issueRefUrl = "https://example.test/issues/12", issueRefState = state, issueRefBody = ""}

specification :: Milestone.Spec
specification =
  Milestone.Spec
    { specSource = FromProposal
    , specMilestone = Just "1"
    , specCriteria = [criterion "A1" "The tool runs.", criterion "A2" "Errors are explained."]
    , specNotJudged = ["D9"]
    , specProposal = Nothing
    , specChampionLines = []
    , specOrganization = Nothing
    , specNotes = []
    }

start :: StartArtifact
start =
  StartArtifact
    { startIssue = 12
    , startRun =
        RunInfo
          { runId = 3
          , runAttempt = 1
          , runAt = at
          , runTrigger = ByCommand
          , runMode = Review
          , runStarter = Just "alice"
          , runForce = False
          , runCharged = True
          , runCommentId = Nothing
          , runLocal = False
          }
    , startGo = True
    , startReason = ""
    , startDeadline = at
    , startAsOf = Nothing
    , startBot = BotInfo{botLogin = "bot[bot]", botCommit = "0123456789abcdef", botVersion = "0.3.0"}
    , startState = emptyState 12
    , startComment = Nothing
    , startOnFailure = Nothing
    , startReaction = Nothing
    , startGrantees = ["grantee-one"]
    , startChampions = ["champ-one"]
    , startReviewers = []
    , startTagging = noTagging
    , startAreas = []
    }

checks :: IssueState -> StaticAnalysisArtifact
checks state =
  StaticAnalysisArtifact
    { checksContext = Context{contextIssue = issueRef state, contextSpec = specification, contextDelivery = [], contextLater = [], contextTargets = []}
    , checksUnlinked = []
    , checksChecklist = Checklist{checklistVersion = "", checklistNote = "", checklistItems = []}
    , checksChecks = []
    , checksGates = [GateResult{gateId = "G1", gateTitle = "Gate one", gateLevel = GatePass, gateSummary = "The committee accepted the proposal.", gateLinks = []}]
    , checksNotes = []
    , checksReportHash = "hash"
    , checksUnchanged = False
    }

evidence :: EvidenceArtifact
evidence =
  EvidenceArtifact
    { evidenceCompleteness =
        Completeness
          { completenessNoReport = False
          , completenessItems =
              [ CheckedItem
                  { checkedId = "EC-1"
                  , checkedTitle = "A public link"
                  , checkedState = Missing
                  , checkedBlocks = True
                  , checkedWhy = Just "The report does not link it."
                  , checkedAsk = "Add a link to the delivered work"
                  }
              ]
          , completenessCriteria = []
          , completenessChecklist = "1"
          }
    , evidenceMap = Nothing
    , evidenceStop = True
    , evidenceAiSkipped = Nothing
    , evidenceSpend = memptySpend
    }

memptySpend :: Spend
memptySpend = noSpend

claim :: VerifiedClaim
claim =
  VerifiedClaim
    { claimId = "abc123"
    , claimInput = TextAtRef "example/repo" "README.md" 1 2
    , claimTrust = Harness
    , claimStanding = Observed
    , claimSummary = "README says it runs"
    , claimQuote = Nothing
    , claimSources = ["https://source.example/readme"]
    }

verdict :: Text -> Verdict -> Text -> ItemVerdict
verdict ident kind reason =
  ItemVerdict
    { verdictItem = ident
    , verdictVerdict = kind
    , verdictReason = reason
    , verdictChecked = if kind == HeadsUp then Just "README.md at the delivered commit." else Nothing
    , verdictClaims = ["abc123"]
    , verdictRefutation = Just Confirmed
    }

assessment :: [ItemVerdict] -> Assessment
assessment verdicts = Assessment{assessmentVerdicts = verdicts, assessmentClaims = [claim], assessmentModel = "test-model", assessmentStopped = Nothing}

rechecked :: [ItemVerdict] -> Rechecked
rechecked verdicts = Rechecked{recheckedVerdicts = verdicts, recheckedClaims = Map.fromList [(claimId claim, claim)], recheckedDropped = []}

runRecord :: RunRecord
runRecord =
  RunRecord
    { recordId = "a1"
    , recordRepo = "example/repo"
    , recordSha = "0123456789abcdef0123"
    , recordCommand = "cargo test"
    , recordStatus = Pass
    , recordDetail = "The tests passed."
    , recordExit = Just 0
    , recordTimedOut = False
    , recordNetwork = Offline
    , recordTests = Just (TestCounts{testsPassed = 3, testsFailed = 1, testsSkipped = 1, testsPrintedSkip = 1})
    , recordLog = Just LogFile{logName = "a1.log", logBytes = 120, logSha256 = "0123456789abcdef"}
    }

result :: SandboxResult
result = SandboxResult{resultPlanSha256 = "plan", resultIssue = 12, resultRun = 3, resultRuns = [runRecord], resultNotes = []}

review :: IssueState -> [ItemVerdict] -> ReviewData
review state verdicts =
  ReviewData
    { reviewStart = start
    , reviewChecks = checks state
    , reviewEvidence = Just evidence
    , reviewInvestigate = Nothing
    , reviewAssess = Just (AssessArtifact{assessAssessment = Just (assessment verdicts), assessAiSkipped = Nothing, assessSandboxRefused = Nothing, assessSpend = memptySpend})
    , reviewResult = Just result
    , reviewSandboxNote = Nothing
    , reviewBoard = Just EvidenceIncomplete
    , reviewDailyRuns = 3
    }

-- | The whole comment of a review whose one verdict cites a claim the
-- second read confirmed at an address, and the addresses the posting
-- policy allows it to link.
citing :: Text -> (Text, Set Text)
citing address = (withState (emptyState 12) (renderComment (review Open verdicts) confirmed), allowedLinks (review Open verdicts) confirmed)
  where
    source = claim{claimSources = [address]}
    verdicts = [verdict "A1" Met "The SDK is published."]
    confirmed = (rechecked verdicts){recheckedClaims = Map.fromList [(claimId source, source)]}

-- | The comment of a review whose evidence check decided these items and
-- criteria.
withEvidence :: [CheckedItem] -> [CriterionEvidence] -> Text
withEvidence items criteria = renderComment (review Open []){reviewEvidence = Just decided} (rechecked [])
  where
    decided = evidence{evidenceCompleteness = (evidenceCompleteness evidence){completenessItems = items, completenessCriteria = criteria}}

spec :: H.Spec
spec = do
  describe "renderComment" $ do
    let verdicts = [verdict "A1" Met "The README shows the command.", verdict "A2" HeadsUp "The parser reports errors."]
        body = renderComment (review Open verdicts) (rechecked verdicts)
        -- the comment of a review whose one run the host did not start, for the reason given
        notRunBody why run = renderComment (review Open verdicts){reviewResult = Just result{resultRuns = [run{recordStatus = Unverified, recordDetail = "not run: " <> why, recordExit = Nothing, recordTests = Nothing, recordLog = Nothing}]}} (rechecked verdicts)
        noReport = evidence{evidenceCompleteness = (evidenceCompleteness evidence){completenessNoReport = True}}
        -- the whole comment of a review that read no report, when these accounts outside the grant posted one
        unread accounts = withState (emptyState 12) (renderComment (review Open verdicts){reviewChecks = (checks Open){checksUnlinked = accounts, checksChecks = deliveryCheck accounts []}, reviewEvidence = Just noReport} (rechecked verdicts))

    it "writes a criterion line with its id, verdict and sources" $ do
      body `shouldSatisfy` T.isInfixOf "**A1**"
      body `shouldSatisfy` T.isInfixOf "**Met**"
      body `shouldSatisfy` T.isInfixOf "README says it runs"

    it "writes a heads-up line with what the review checked and what it found" $
      body `shouldSatisfy` T.isInfixOf "**Heads-up**. Checked: README.md at the delivered commit. Found: The parser reports errors."

    it "writes the evidence-incomplete section with an ask" $ do
      body `shouldSatisfy` T.isInfixOf "### Evidence check: incomplete"
      body `shouldSatisfy` T.isInfixOf "` **A public link.** The report does not link it. Add a link to the delivered work."
      body `shouldSatisfy` T.isInfixOf "The review stopped before checking the acceptance criteria.\nEdit the delivery report and the check runs again. The grantee has 3 runs a day, edits included. A listed reviewer can continue the review without these with `/verify`."

    it "gives the one reason the review went on past missing evidence" $ do
      let goneOn run = renderComment (review Open []){reviewStart = start{startRun = run, startChampions = ["Champ-One"]}, reviewEvidence = Just evidence{evidenceStop = False}} (rechecked [])
          because reason = T.isInfixOf ("The review continued even though evidence is missing, because " <> reason <> ".")
          byCommand = startRun start
      goneOn byCommand{runForce = True} `shouldSatisfy` because "a listed reviewer, `alice`, started it"
      goneOn byCommand{runTrigger = ByLabel, runForce = True} `shouldSatisfy` because "a listed reviewer, `alice`, started it"
      goneOn byCommand{runStarter = Just "CHAMP-one", runForce = True} `shouldSatisfy` because "the milestone's champion, `CHAMP-one`, started it"
      goneOn byCommand{runTrigger = ByManual, runForce = True} `shouldSatisfy` because "`alice` started it by hand"
      goneOn byCommand{runTrigger = ByManual, runMode = Measure, runForce = True} `shouldSatisfy` because "it is a measurement run"
      -- a run that names nobody who started it
      goneOn byCommand{runStarter = Nothing, runForce = True} `shouldSatisfy` because "a listed reviewer started it"
      goneOn byCommand{runTrigger = ByManual, runStarter = Nothing, runForce = True} `shouldSatisfy` because "it was started by hand"

    it "says neither that the review stopped nor why it went on when no evidence is missing" $ do
      let complete = withEvidence [] []
      complete `shouldSatisfy` T.isInfixOf "### Evidence check: complete\n"
      complete `shouldSatisfy` (not . T.isInfixOf "The review stopped")
      complete `shouldSatisfy` (not . T.isInfixOf "The review continued")

    it "names under the evidence item each criterion that has no evidence, with why" $ do
      let item = CheckedItem{checkedId = "EC-G2", checkedTitle = "Evidence for each acceptance criterion", checkedState = Missing, checkedBlocks = True, checkedWhy = Just "No evidence is given for 1 of 2 criteria.", checkedAsk = "Under each criterion, give at least one thing a reviewer can open"}
          statement = CriterionEvidence{criterionEvidenceItem = "A2", criterionEvidenceState = NoEvidence, criterionEvidenceWhy = Just "the report gives only a statement for it, with nothing a reviewer can open"}
      withEvidence [item] [statement]
        `shouldSatisfy` T.isInfixOf "A2, \"Errors are explained.\": the report gives only a statement for it, with nothing a reviewer can open."

    it "lists the missing items that do not stop the review in a fold of their own" $ do
      let versions = CheckedItem{checkedId = "EC-02", checkedTitle = "Required and supported versions", checkedState = Missing, checkedBlocks = False, checkedWhy = Just "The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version.", checkedAsk = "State the Daml SDK, Canton and toolchain versions"}
          comment = withEvidence [versions] []
      comment `shouldSatisfy` T.isInfixOf "Reviewers have also asked for these on this kind of milestone (1). They do not stop the review."
      comment `shouldSatisfy` T.isInfixOf "**Required and supported versions.** The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version."

    it "adds no full stop to an item's title that ends with a question mark" $ do
      let asked = CheckedItem{checkedId = "EC-02", checkedTitle = "Which versions are supported?", checkedState = Missing, checkedBlocks = False, checkedWhy = Just "The report states none.", checkedAsk = "State the versions"}
      withEvidence [asked] [] `shouldSatisfy` T.isInfixOf "` **Which versions are supported?** The report states none."

    it "lists the items asked only for criteria whose evidence went to the committee" $ do
      let nodeSteps = CheckedItem{checkedId = "EC-08", checkedTitle = "Steps that need a node, and proof they ran", checkedState = CantVerify, checkedBlocks = False, checkedWhy = Just "No network, steps, log or update IDs are given for the steps that need a node.", checkedAsk = "Say which network and how it starts"}
          held = withEvidence [nodeSteps] []
      held `shouldSatisfy` T.isInfixOf "so they are Can't verify and do not stop the review:"
      held `shouldSatisfy` T.isInfixOf "**Steps that need a node, and proof they ran.** No network, steps, log or update IDs are given for the steps that need a node."

    it "says the evidence check is partly done when the evidence map was not made" $ do
      let undecided ident = CriterionEvidence{criterionEvidenceItem = ident, criterionEvidenceState = Undecided, criterionEvidenceWhy = Just "the evidence map was not made in this run"}
      withEvidence [] [undecided "A1", undecided "A2"]
        `shouldSatisfy` T.isInfixOf "### Evidence check: partly checked\n\nThe evidence map was not made in this run; the evidence for each criterion is left to the review."

    it "writes a gate line" $ do
      body `shouldSatisfy` T.isInfixOf "**Gate one**"
      body `shouldSatisfy` T.isInfixOf "Pass"

    it "states the test counts of a run" $ do
      body `shouldSatisfy` T.isInfixOf "2 passed"
      body `shouldSatisfy` T.isInfixOf "1 failed"
      body `shouldSatisfy` T.isInfixOf "1 skipped"
      body `shouldSatisfy` T.isInfixOf "1 printed a skip"

    it "gives the network, the exit and the log of a run that started" $
      body `shouldSatisfy` T.isInfixOf "`cargo test` on `example/repo` at `0123456789ab`, with no network: exit 0, 2 passed, 1 failed, 1 skipped, 1 printed a skip. Log: `a1.log`, sha256 `0123456789ab`."

    it "says why a run did not run, in place of its network, exit and counts" $
      notRunBody "the repository has no readable go.mod at the delivered commit" runRecord
        `shouldSatisfy` T.isInfixOf "`cargo test` on `example/repo` at `0123456789ab`: not run: the repository has no readable go.mod at the delivered commit."

    it "keeps each run on one line and shows no hidden character, whatever the repository it names holds" $
      notRunBody "the repository is not one this review delivered" runRecord{recordRepo = "x/y\x202E\n\n## A1: Met"}
        `shouldSatisfy` T.isInfixOf "on `x/y ## A1: Met` at `0123456789ab`: not run:"

    it "names no commit for a run on a repository the review did not deliver" $
      notRunBody "the repository is not one this review delivered" runRecord{recordRepo = "other/repo", recordSha = ""}
        `shouldSatisfy` T.isInfixOf "`cargo test` on `other/repo`: not run: the repository is not one this review delivered."

    it "names no command for a repository whose runs could not be planned" $
      notRunBody "its build files could not be read" runRecord{recordId = "repo-1a2b3c4d", recordCommand = ""}
        `shouldSatisfy` T.isInfixOf "Run repo-1a2b3c4d on `example/repo` at `0123456789ab`: not run: its build files could not be read."

    it "keeps the counts line, the disclaimer and the footer, and gives no overall label" $ do
      body `shouldSatisfy` T.isInfixOf "**Counts per verdict:**"
      body `shouldSatisfy` T.isInfixOf disclaimer
      body `shouldSatisfy` T.isInfixOf "To mark a line wrong"
      body `shouldSatisfy` (not . T.isInfixOf "Overall")

    it "lists the criteria not judged at this milestone" $
      body `shouldSatisfy` T.isInfixOf "so they are not judged here:\n\n- D9"

    it "escapes hostile text but keeps a backquoted span as code" $ do
      let hostile = "@someone #12 <img> [link](https://evil.example)"
          hostileCriterion = criterion "A1" hostile
          hostileSpec = specification{specCriteria = [hostileCriterion]}
          hostileChecks =
            (checks Open)
              { checksContext = (checksContext (checks Open)){contextSpec = hostileSpec}
              }
          hostileVerdict = verdict "A1" Met "The value is `foo` and @someone #12 <img> [link](https://evil.example)."
          hostileReview = (review Open [hostileVerdict]){reviewChecks = hostileChecks}
          hostileBody = renderComment hostileReview (rechecked [hostileVerdict])
      hostileBody `shouldSatisfy` (not . T.isInfixOf "@someone")
      hostileBody `shouldSatisfy` T.isInfixOf "@\x200dsomeone"
      hostileBody `shouldSatisfy` (not . T.isInfixOf "#12")
      hostileBody `shouldSatisfy` (not . T.isInfixOf "<img>")
      hostileBody `shouldSatisfy` T.isInfixOf "&lt;img&gt;"
      hostileBody `shouldSatisfy` (not . T.isInfixOf "](https://evil.example)")
      hostileBody `shouldSatisfy` T.isInfixOf "`foo`"

    it "names the authors of a report that a listed reviewer linked to the grant, in any letter case, when the review reads only theirs" $ do
      let byOutsider = ReportComment{reportId = 5, reportAuthor = "outsider", reportCreatedAt = at, reportEditedAt = Nothing, reportUrl = "https://example.test/issues/12#issuecomment-5", reportBody = "Delivered."}
          linked = start{startState = (emptyState 12){stateLinked = ["Outsider"]}}
          reading delivery = renderComment (review Open verdicts){reviewStart = linked, reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextDelivery = delivery}}} (rechecked verdicts)
      reading [byOutsider] `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Report by `outsider`, linked to the grant by a listed reviewer · Delivered: "
      reading [byOutsider{reportAuthor = "grantee-one"}, byOutsider] `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Delivered: "
      reading [] `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Delivered: "

    it "says that a report by an account not linked to the grant was not read, and how a listed reviewer links it, with no mention" $ do
      let unlinkedBody = unread ["outsider"]
      unlinkedBody `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Report by `outsider`, not linked to the grant, not read · Delivered: "
      unlinkedBody
        `shouldSatisfy` T.isInfixOf
          "### Evidence check: report not linked to the grant\n\nA delivery report by `outsider` was found. This account is not linked to the grant. \
          \A listed reviewer can link it and start the review with `/verify @outsider`.\n"
      unlinkedBody
        `shouldSatisfy` T.isInfixOf
          "**Delivery report.** none found from an account linked to the grant; report by `outsider`, not linked to the grant, not read. MS-DELIVERY, a tool rule"
      checkPublish 12 [] unlinkedBody Nothing `shouldBe` []

    it "gives each account not linked to the grant its own line in the evidence check" $
      unread ["outsider", "other"]
        `shouldSatisfy` T.isInfixOf "with `/verify @outsider`.\nA delivery report by `other` was found. "

    it "says that no report was found, and names no account, when nobody posted one" $ do
      unread [] `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Delivered: "
      unread []
        `shouldSatisfy` T.isInfixOf
          "### Evidence check: no delivery report\n\nNo delivery report was found on this issue, so there is no evidence to check yet.\n"
      unread [] `shouldSatisfy` T.isInfixOf "**Delivery report.** none found. MS-DELIVERY, a tool rule"

    it "shows a backquote in the detail of any check but the delivery check as text" $ do
      let named = map (\c -> c{checkRule = "MS-NAMES", checkSubject = "Settings", checkDetail = "The README tells users to set `TOKEN`"}) (deliveryCheck [] [])
          namedBody = renderComment (review Open verdicts){reviewChecks = (checks Open){checksChecks = named}} (rechecked verdicts)
      namedBody `shouldSatisfy` T.isInfixOf "**Settings.** The README tells users to set \\`TOKEN\\`. MS-NAMES, a tool rule"

    it "says a closed issue is retrospective, and tags nobody" $ do
      let closedBody = renderComment (review Closed [verdict "A1" Met "The README shows the command."]) (rechecked [verdict "A1" Met "The README shows the command."])
          note = "This issue is closed, so this review is retrospective: it tags nobody and leaves the board as it is."
      closedBody `shouldSatisfy` T.isInfixOf note
      countOccurrences "@champ-one" closedBody `shouldBe` 0
      notices (review Closed []) `shouldSatisfy` elem note

  describe "a link to a confirmed source" $ do
    it "writes the letter after an @ of an npm address in its percent form, so that the posting checks read no mention" $ do
      let (body, allowed) = citing "https://www.npmjs.com/package/@partylayer/sdk/v/0.16.0"
      checkPublish 12 [] body Nothing `shouldBe` []
      linkProblems allowed body `shouldBe` []
      map linkUrl (links body) `shouldBe` ["https://www.npmjs.com/package/@%70artylayer/sdk/v/0.16.0"]

    it "writes the letter after an @ in its percent form on npmjs.com, which redirects to www.npmjs.com" $ do
      let (body, allowed) = citing "https://npmjs.com/package/@partylayer/sdk/v/0.16.0"
      checkPublish 12 [] body Nothing `shouldBe` []
      linkProblems allowed body `shouldBe` []
      map linkUrl (links body) `shouldBe` ["https://npmjs.com/package/@%70artylayer/sdk/v/0.16.0"]

    it "writes the letter after an @ in its percent form on www.github.com, which redirects to github.com" $ do
      let (body, allowed) = citing "https://www.github.com/acme/sdk/tree/main/packages/@acme/ledger"
      checkPublish 12 [] body Nothing `shouldBe` []
      linkProblems allowed body `shouldBe` []
      map linkUrl (links body) `shouldBe` ["https://www.github.com/acme/sdk/tree/main/packages/@%61cme/ledger"]

    it "shows an address with an @ on another host as code" $ do
      let (body, _) = citing "https://blog.example.org/@someone/the-guide"
      checkPublish 12 [] body Nothing `shouldBe` []
      links body `shouldBe` []
      body `shouldSatisfy` T.isInfixOf "`https://blog.example.org/@someone/the-guide`"

    it "shows a GitHub address with a non-ASCII letter after an @ as code, so that the posting checks read no mention" $ do
      let (body, _) = citing "https://github.com/@émile/notes"
      checkPublish 12 [] body Nothing `shouldBe` []
      links body `shouldBe` []
      body `shouldSatisfy` T.isInfixOf "`https://github.com/@émile/notes`"

    it "links an address that holds a character reference as it was confirmed" $ do
      let (body, allowed) = citing "https://docs.example.org/guide?part=2&amp;lang=en"
      linkProblems allowed body `shouldBe` []
      map linkUrl (links body) `shouldBe` ["https://docs.example.org/guide?part=2&amp;lang=en"]

  describe "fitComment" $ do
    it "closes an open fold and code fence before the cut note, keeping the counts and footer" $ do
      let long = "LONG" <> T.replicate 70_000 "x"
          body =
            T.intercalate
              "\n"
              [ "Intro"
              , "<details><summary>Passed checks (1)</summary>"
              , ""
              , "```"
              , "a line"
              , long
              , ""
              , "**Counts per verdict:** Met 1 · Partly met 0."
              , ""
              , "<sub>To mark a line wrong, comment `/wrong <id>` on this issue.</sub>"
              ]
          fitted = fitComment (emptyState 12) body
      fitted `shouldSatisfy` T.isInfixOf "</details>\n\n_Cut to fit a comment."
      fitted `shouldSatisfy` T.isInfixOf "**Counts per verdict:**"
      fitted `shouldSatisfy` T.isInfixOf "To mark a line wrong"
      fitted `shouldSatisfy` (not . T.isInfixOf "LONG")
      T.length fitted `shouldSatisfy` (< maxChars)

    it "fits the whole comment, its marker and a long state line included, so that the writer accepts it" $ do
      let state = (emptyState 12){stateRuns = [RunEntry{entryRun = run, entryAt = at, entryBy = Just "grantee-one", entryVia = ByCommand, entryCharged = True, entryRefunded = False} | run <- [1 .. 20]]}
          passed = "- `256042` **A package link.** The package is on crates.io. MS-EVIDENCE, a tool rule"
          -- 750 lines fit without the marker and the state line; 800 do not
          body n = T.intercalate "\n" (replicate n passed <> ["", "**Counts per verdict:** Met 1 · Partly met 0.", "", "<sub>To mark a line wrong, comment `/wrong <id>` on this issue.</sub>"])
      checkComment (fitComment state (body 750)) `shouldBe` Right ()
      checkComment (fitComment state (body 800)) `shouldBe` Right ()

  describe "sourceWords" $
    it "links a confirmed https address but shows a run's id, a Scan path and a code check's id as code" $ do
      let cited ident input summary source = claim{claimId = ident, claimInput = input, claimSummary = summary, claimSources = [source]}
          claims =
            [ claim
            , cited "def456" (RunResult "a1") "run a1, exit 0" "run a1"
            , cited "fed789" (ScanFact "/v0/dso" "/dso_party_id") "the DSO party" "Scan GET /v0/dso"
            , cited "bead01" (CodeCheck "1e4bb1") "MS-NAMES passed" "code check 1e4bb1"
            ]
          confirmed = (rechecked []){recheckedClaims = Map.fromList [(claimId c, c) | c <- claims]}
      sourceWords confirmed (numberedSources confirmed (map claimId claims))
        `shouldBe` "[README says it runs](<https://source.example/readme>); run a1, exit 0 `run a1`; the DSO party `Scan GET /v0/dso`; MS-NAMES passed `code check 1e4bb1`"
      confirmedUrls confirmed `shouldBe` ["https://source.example/readme"]

-- | How often a text occurs in another, counted without overlapping.
countOccurrences :: Text -> Text -> Int
countOccurrences needle hay
  | T.null needle = 0
  | otherwise = go 0 hay
  where
    go n text = case T.breakOn needle text of
      (_, rest) | T.null rest -> n
      (_, rest) -> go (n + 1) (T.drop (T.length needle) rest)
