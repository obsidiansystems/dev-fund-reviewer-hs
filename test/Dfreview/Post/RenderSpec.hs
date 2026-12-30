-- | What a reader of the posted comment sees: the summary, the criteria,
-- the evidence ask, the gates, the runs and the footer, with the text a
-- submission or the model wrote shown safely.
module Dfreview.Post.RenderSpec (spec, checks, start, claim, deciding, unfinished, review, verdict, confirming) where

import Control.Monad (forM_)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Delivered (BranchHead (..), GuessedBranch (..), guessedTarget)
import Dfreview.Config (disclaimer)
import Dfreview.Config.Rules (check)
import Dfreview.Evidence.Checklist (Checklist (..))
import Dfreview.Job.Checks (deliveryCheck)
import Dfreview.Markdown (Link (..), links)
import Dfreview.MonthlyTotalsSpec (costing)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Policy (allowedLinks, checkPublish, linkProblems)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render
import Dfreview.Post.Render.Checks (checkSources, checkWords, guessedChecks, listedChecks)
import Dfreview.Post.Render.Criteria (criterionSources, namedCriterion, outsideWords)
import Dfreview.Post.Render.Evidence (criteriaLines, droppedWords)
import Dfreview.Post.Render.Gates (gateSources)
import Dfreview.Post.Render.Notices (amountNotice, notices)
import Dfreview.Post.Render.Sources (confirmedUrls, lineOfProposal, numberedSources, sourceWords)
import Dfreview.State (withState)
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , EvidenceArtifact (..)
  , InvestigateArtifact (..)
  , PassCost (..)
  , Spend (..)
  , StaticAnalysisArtifact (..)
  , UnreadRepo (..)
  , noSpend
  )
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..), Status (..), TestCounts (..), findingId)
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), SpecDoc (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), DroppedAsk (..), EvidenceMap (..), ItemState (..))
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..))
import Dfreview.Types.Milestone
  ( Context (..)
  , Criterion (..)
  , CriterionKind (..)
  , IssueRef (..)
  , IssueState (..)
  , Proposal (..)
  , ReportComment (..)
  , Spec (..)
  , SpecSource (..)
  , Target (..)
  )
import Dfreview.Types.Milestone qualified as Milestone
import Dfreview.Types.People (noTagging)
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..), Trigger (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..), SandboxResult (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Dfreview.Types.TestMilestone (openProposal)
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Refutation (..), Verdict (..))
import Dfreview.Types.Writes (BoardOutcome (..), StartArtifact (..))
import Dfreview.Write.Check (checkComment)
import Test.Hspec
import Test.Hspec qualified as H

at :: UTCTime
at = UTCTime (fromGregorian 2026 1 1) 0

criterion :: Text -> Text -> Criterion
criterion ident text = Criterion{criterionId = ident, criterionKind = Acceptance, criterionText = text, criterionRaw = Nothing, criterionLine = 1}

issueRef :: IssueState -> IssueRef
issueRef state = IssueRef{issueRefNumber = 12, issueRefTitle = "Milestone 1", issueRefUrl = "https://example.test/issues/12", issueRefState = state, issueRefBody = ""}

specification :: Milestone.Spec
specification =
  Milestone.Spec
    { specSource = FromProposal
    , specMilestone = Just "1"
    , specCriteria = [criterion "A1" "The tool runs;", criterion "A2" "Errors are explained."]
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
          , runTeamStaff = Just False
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
    { checksContext = Context{contextIssue = issueRef state, contextSpec = specification, contextDelivery = [], contextLater = [], contextEarlier = [], contextOthers = [], contextTargets = []}
    , checksUnlinked = []
    , checksUnlinkedCommenters = []
    , checksBareComments = []
    , checksChecklist = Checklist{checklistVersion = "", checklistNote = "", checklistItems = []}
    , checksChecks = []
    , checksGates = [GateResult{gateId = "G1", gateTitle = "Gate one", gateLevel = GatePass, gateSummary = "The committee accepted the proposal.", gateLinks = []}]
    , checksNotes = []
    , checksUnread = []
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
    , evidenceModel = Nothing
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
rechecked = confirming [claim]

-- | The outcome of a second read that confirmed these claims.
confirming :: [VerifiedClaim] -> [ItemVerdict] -> Rechecked
confirming claims verdicts = Rechecked{recheckedVerdicts = verdicts, recheckedClaims = Map.fromList [(claimId c, c) | c <- claims], recheckedDropped = [], recheckedChecks = []}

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

-- | The first pass's artifact, with the line of the team's that run a1 follows.
investigated :: ClaimInput -> InvestigateArtifact
investigated step =
  InvestigateArtifact
    { investigateVerdicts = []
    , investigateClaims = []
    , investigateQueued = []
    , investigateSteps = Map.fromList [("a1", step)]
    , investigateAiSkipped = Nothing
    , investigateSpend = memptySpend
    }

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
    , reviewLogs = []
    , reviewBoard = Just EvidenceIncomplete
    , reviewDailyRuns = 3
    }

-- | The whole comment of a review, its marker and state line above the body.
wholeComment :: ReviewData -> Rechecked -> Text
wholeComment reviewed confirmed = withState (emptyState 12) (renderComment reviewed confirmed)

-- | The whole comment of a review whose one verdict cites a claim the
-- second read confirmed at an address, and the addresses the posting
-- policy allows it to link.
citing :: Text -> (Text, Set Text)
citing address = (wholeComment reviewed confirmed, allowedLinks reviewed confirmed)
  where
    source = claim{claimSources = [address]}
    verdicts = [verdict "A1" Met "The SDK is published."]
    -- no runs, since the comment would link their logs too
    reviewed = (review Open verdicts){reviewResult = Nothing}
    confirmed = confirming [source] verdicts

-- | The comment of a review whose evidence check decided these items and
-- criteria, with no evidence map.
withEvidence :: [CheckedItem] -> [CriterionEvidence] -> Text
withEvidence = withMap Nothing

-- | The comment of a review whose evidence check made this evidence map and
-- decided these items and criteria.
withMap :: Maybe EvidenceMap -> [CheckedItem] -> [CriterionEvidence] -> Text
withMap made items criteria = renderComment (review Open []){reviewEvidence = Just (deciding made items criteria)} (rechecked [])

-- | An evidence check that made this evidence map and decided these items
-- and criteria.
deciding :: Maybe EvidenceMap -> [CheckedItem] -> [CriterionEvidence] -> EvidenceArtifact
deciding made items criteria = evidence{evidenceMap = made, evidenceCompleteness = (evidenceCompleteness evidence){completenessItems = items, completenessCriteria = criteria}}

-- | An evidence map that did not finish.
unfinished :: EvidenceMap
unfinished = EvidenceMap{evidenceMapFinished = False, evidenceMapMappings = [], evidenceMapClaims = [], evidenceMapDropped = []}

-- | A criterion whose evidence no evidence map decided.
undecided :: Text -> CriterionEvidence
undecided ident = CriterionEvidence{criterionEvidenceItem = ident, criterionEvidenceState = Undecided, criterionEvidenceWhy = Nothing}

-- | A delivery report of the grantee with this text.
report :: Text -> ReportComment
report said =
  ReportComment
    { reportId = 5
    , reportAuthor = "grantee-one"
    , reportCreatedAt = at
    , reportEditedAt = Nothing
    , reportUrl = "https://example.test/issues/12#issuecomment-5"
    , reportBody = said
    }

-- | A delivered repository at a commit that the report names.
target :: Target
target = Target{targetRepo = "acme/sdk", targetSha = "0123456789abcdef", targetHow = "release v1.0.0 named in the delivery report", targetGuessed = False, targetBeforeReport = True, targetAlsoNamed = []}

-- | The comment of a review whose one run this is.
withRun :: RunRecord -> Text
withRun run = renderComment (review Open []){reviewResult = Just result{resultRuns = [run]}} (rechecked [])

-- | A comment just too long to post whole.
longComment :: Text
longComment = T.replicate maxChars "x"

spec :: H.Spec
spec = do
  describe "renderComment" $ do
    let verdicts = [verdict "A1" Met "The README shows the command.", verdict "A2" HeadsUp "The parser reports errors."]
        body = renderComment (review Open verdicts) (rechecked verdicts)
        -- the comment of a review whose one run the host did not start, for the reason given
        notRunBody why run = withRun run{recordStatus = Unverified, recordDetail = "not run: " <> why, recordExit = Nothing, recordTests = Nothing, recordLog = Nothing}
        noReport = evidence{evidenceCompleteness = (evidenceCompleteness evidence){completenessNoReport = True}}
        -- the comment of a review that read these reports, took these repositories as delivered and made these checks
        delivering reports targets found =
          renderComment (review Open verdicts){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextDelivery = reports, contextTargets = targets}, checksChecks = found}} (rechecked verdicts)
        -- the comment of a review whose criteria were read from this proposal
        proposing proposal =
          renderComment (review Open verdicts){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = specification{specProposal = Just proposal}}}} (rechecked verdicts)
        -- a review that read no report, when these accounts outside the grant posted one, and its whole comment
        unreadReview accounts = (review Open verdicts){reviewChecks = (checks Open){checksUnlinked = accounts, checksChecks = deliveryCheck accounts []}, reviewEvidence = Just noReport}
        unread accounts = unreadWith accounts id
        -- the same comment with this change to what the checks found
        unreadWith accounts change =
          let unreported = unreadReview accounts
           in wholeComment unreported{reviewChecks = change (reviewChecks unreported)} (rechecked verdicts)
        -- what the section of the code checks says when no delivered repository was read
        noRepository =
          "The files, license, CI and settings were not checked, because no delivered repository was read. \
          \They are checked when the report links the delivered repository and the bot can read it.\n"

    it "writes a criterion line with its id, verdict and sources" $ do
      body `shouldSatisfy` T.isInfixOf "**A1**"
      body `shouldSatisfy` T.isInfixOf "**Met**"
      body `shouldSatisfy` T.isInfixOf "README says it runs"

    it "writes no sources after a verdict that cites none" $ do
      let bare = (verdict "A1" CannotVerify "The review did not reach this criterion."){verdictClaims = []}
      renderComment (review Open [bare]) (rechecked [bare]) `shouldSatisfy` T.isInfixOf "**Can't verify**. The review did not reach this criterion.\n"

    it "says of a criterion with no verdict only that" $
      renderComment (review Open []) (rechecked []) `shouldSatisfy` T.isInfixOf "** The tool runs: **No verdict**.\n"

    it "writes a heads-up line with what the review checked and what it found" $
      body `shouldSatisfy` T.isInfixOf "Errors are explained: **Heads-up**. Checked: README.md at the delivered commit. Found: The parser reports errors."

    it "says under the criteria what a heads-up is, when there is one" $ do
      let said = T.isInfixOf "\n\nA heads-up gives no verdict: the criterion needs a person's quality call.\n"
      body `shouldSatisfy` said
      renderComment (review Open []) (rechecked []) `shouldSatisfy` (not . said)

    describe "when the assess job made no assessment" $ do
      let skipped = AssessArtifact{assessAssessment = Nothing, assessAiSkipped = Just "the model's API answered 401", assessSandboxRefused = Nothing, assessSpend = memptySpend}
          comment checked = renderComment (review Open []){reviewEvidence = Just checked{evidenceStop = False}, reviewAssess = Just skipped} (rechecked [])
          because why = T.isInfixOf ("The AI review did not run (" <> why <> "), so no criterion has a verdict.")
          -- the notices that follow this one on an issue in this state, with these champions and reports
          afterwards state champions reports =
            drop 1 . dropWhile (/= "The AI review did not run (the model's API answered 401), so no criterion has a verdict.") . filter (/= "") $
              notices
                (review state [])
                  { reviewStart = start{startChampions = champions}
                  , reviewChecks = (checks state){checksContext = (checksContext (checks state)){contextDelivery = reports}}
                  , reviewAssess = Just skipped
                  }

      it "says why the AI review did not run, and calls no criterion Can't verify" $ do
        comment evidence `shouldSatisfy` because "the model's API answered 401"
        comment evidence `shouldSatisfy` T.isInfixOf "\n> Model: none, the AI review did not run."
        T.count "**No verdict**" (comment evidence) `shouldBe` 2
        comment evidence `shouldSatisfy` (not . T.isInfixOf "Can't verify")

      it "says in the header and in the notice that the AI review did not finish, once the model had answered a pass that judges" $ do
        let answered = PassCost{passCostName = "investigate", passCostUsd = 0.5, passCostTurns = 1, passCostStopped = Just "the model's API answered 401"}
            begun = renderComment (review Open []){reviewEvidence = Just evidence{evidenceStop = False}, reviewAssess = Just skipped{assessSpend = Spend [answered]}} (rechecked [])
        begun `shouldSatisfy` T.isInfixOf "\n> Model: none, the AI review did not finish."
        begun `shouldSatisfy` T.isInfixOf "The AI review did not finish (the model's API answered 401), so no criterion has a verdict."

      it "names in the header the model that looked for the evidence, when the review stopped there and when it did not finish" $ do
        let asked = evidence{evidenceModel = Just "claude-opus-5-5", evidenceSpend = Spend [costing 0.1]}
        renderComment (review Open []){reviewEvidence = Just asked, reviewAssess = Nothing} (rechecked [])
          `shouldSatisfy` T.isInfixOf "\n> Model: `claude-opus-5-5` for the evidence check, the AI review did not run."
        renderComment (review Open []){reviewEvidence = Just asked{evidenceStop = False}, reviewAssess = Just skipped{assessSpend = Spend [(costing 0.5){passCostName = "investigate"}]}} (rechecked [])
          `shouldSatisfy` T.isInfixOf "\n> Model: `claude-opus-5-5` for the evidence check, the AI review did not finish."

      it "says that a new review starts when the grantee posts or edits a delivery report or on `/verify`" $
        afterwards Open [] [report "Delivered."] `shouldBe` ["The bot starts a new review when the grantee posts or edits a delivery report, or on `/verify`."]

      it "says who can start a new review on a closed issue" $ do
        afterwards Closed [] [report "Delivered."]
          `shouldBe` ["A listed reviewer can start a new review with `/verify`."]
        afterwards Closed ["champ-one"] [report "Delivered."]
          `shouldBe` ["A listed reviewer or the milestone's champion can start a new review with `/verify`."]

      it "says nothing of another review when no report was read" $
        [afterwards state [] [] | state <- [Open, Closed]] `shouldBe` [[], []]

      it "says that a reviewer has to check which criteria have evidence, when no evidence map finished" $ do
        forM_ [Nothing, Just unfinished] $ \made ->
          comment (deciding made [] [undecided "A1"])
            `shouldSatisfy` T.isInfixOf "### Evidence check: partly checked\n\nThe bot did not check which criteria have evidence, so a reviewer has to.\n"
        comment (deciding Nothing [] []) `shouldSatisfy` (not . T.isInfixOf "so a reviewer has to")

      it "gives the evidence check's reason first, unless that check found no report" $ do
        let noKey = evidence{evidenceAiSkipped = Just "no model credentials"}
        comment noKey `shouldSatisfy` because "no model credentials"
        comment noKey{evidenceCompleteness = (evidenceCompleteness noKey){completenessNoReport = True}} `shouldSatisfy` because "the model's API answered 401"

    it "writes the evidence-incomplete section with an ask" $ do
      body `shouldSatisfy` T.isInfixOf "### Evidence check: incomplete"
      body `shouldSatisfy` T.isInfixOf "` **A public link.** The report does not link it. Add a link to the delivered work."
      body `shouldSatisfy` T.isInfixOf "The review stopped before checking the acceptance criteria.\nEdit the delivery report and the check runs again. The grantee has 3 runs a day, edits included. A listed reviewer or the milestone's champion can continue the review without these with `/verify`."

    it "says only that the bot did not check which criteria have evidence, when the evidence check stopped the review" $ do
      let stopped = deciding (Just unfinished) (completenessItems (evidenceCompleteness evidence)) [undecided "A1"]
      renderComment (review Open []){reviewEvidence = Just stopped, reviewAssess = Nothing} (rechecked [])
        `shouldSatisfy` T.isInfixOf "### Evidence check: incomplete\n\nThe bot did not check which criteria have evidence.\n\n- `"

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

    it "lists the missing items that do not stop the review in a fold of their own, each with what to add" $ do
      let versions = CheckedItem{checkedId = "EC-02", checkedTitle = "Required and supported versions", checkedState = Missing, checkedBlocks = False, checkedWhy = Just "The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version.", checkedAsk = "State the Daml SDK, Canton and toolchain versions"}
          comment = withEvidence [versions] []
      comment `shouldSatisfy` T.isInfixOf "Reviewers have also asked for these on this kind of milestone (1). They do not stop the review."
      comment `shouldSatisfy` T.isInfixOf "**Required and supported versions.** The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version. State the Daml SDK, Canton and toolchain versions."

    it "lists the items that could stop the review and that code could not decide in a fold of their own, each with what is unclear and what to add" $ do
      let version = CheckedItem{checkedId = "EC-G1", checkedTitle = "The delivered version", checkedState = NotDecided, checkedBlocks = True, checkedWhy = Just "The review read no delivered repository.", checkedAsk = "Name a release, a tag or a full commit for each repository."}
          comment = withEvidence [version] []
      comment `shouldSatisfy` T.isInfixOf "### Evidence check: partly checked\n"
      comment `shouldSatisfy` T.isInfixOf "The evidence check did not decide these (1). They do not stop the review."
      comment `shouldSatisfy` T.isInfixOf "` **The delivered version.** The review read no delivered repository. Name a release, a tag or a full commit for each repository."
      withEvidence [version{checkedWhy = Nothing}] [] `shouldSatisfy` T.isInfixOf "` **The delivered version.** Name a release, a tag or a full commit for each repository."

    describe "when the evidence check dropped items from its asks" $ do
      let item ident title = CheckedItem{checkedId = ident, checkedTitle = title, checkedState = Present, checkedBlocks = False, checkedWhy = Nothing, checkedAsk = "Add it"}
          items = [item "EC-02" "Which versions are supported?", item "EC-12" "One hosted docs entry point"]
          -- the comment when it dropped these items, each for the same claim
          dropping idents = withMap (Just unfinished{evidenceMapClaims = [claim], evidenceMapDropped = [DroppedAsk{droppedItem = ident, droppedReason = "The report gives it", droppedClaims = [claimId claim]} | ident <- idents]}) items []

      it "lists them in a fold of their own, in the checklist's order, each with why and the sources cited for it" $ do
        let comment = dropping ["EC-12", "EC-02"]
            -- the lines of their fold, without the ids
            listed = map (T.drop 11) (filter (T.isPrefixOf "- `") (takeWhile (/= "</details>") (T.lines (snd (T.breakOn "need not add these" comment)))))
        comment `shouldSatisfy` T.isInfixOf "<summary>The evidence check found that the report need not add these (2). They do not stop the review.</summary>"
        listed `shouldBe` [title <> " The report gives it. Sources: [README says it runs](<https://source.example/readme>)." | title <- ["**Which versions are supported?**", "**One hosted docs entry point.**"]]

      it "has no such fold when it dropped none" $
        dropping [] `shouldSatisfy` (not . T.isInfixOf "need not add these")

    it "cuts why an item is missing at 400 characters, in the fold too" $ do
      let long blocks = CheckedItem{checkedId = "EC-07", checkedTitle = "Docs agree with the delivery", checkedState = Missing, checkedBlocks = blocks, checkedWhy = Just (T.replicate 401 "a"), checkedAsk = "Make the names match"}
      [withEvidence [long blocks] [] | blocks <- [True, False]] `shouldSatisfy` all (T.isInfixOf ("** " <> T.replicate 399 "a" <> "…."))

    it "adds no full stop to an item's title that ends with a question mark" $ do
      let asked = CheckedItem{checkedId = "EC-02", checkedTitle = "Which versions are supported?", checkedState = Missing, checkedBlocks = False, checkedWhy = Just "The report states none.", checkedAsk = "State the versions"}
      withEvidence [asked] [] `shouldSatisfy` T.isInfixOf "` **Which versions are supported?** The report states none."

    it "lists the items asked only for criteria whose evidence went to the committee or is offered on request" $ do
      let nodeSteps = CheckedItem{checkedId = "EC-08", checkedTitle = "Steps that need a node, and proof they ran", checkedState = CantVerify, checkedBlocks = False, checkedWhy = Just "No network, steps, log or update IDs are given for the steps that need a node.", checkedAsk = "Say which network and how it starts"}
          held = withEvidence [nodeSteps] []
      held `shouldSatisfy` T.isInfixOf "These are asked for only for criteria whose evidence went to the committee or is offered on request, so they are Can't verify and do not stop the review:\n"
      held `shouldSatisfy` T.isInfixOf "**Steps that need a node, and proof they ran.** No network, steps, log or update IDs are given for the steps that need a node."

    it "says the evidence check is partly done when the evidence map was not made" $
      withEvidence [] [undecided "A1", undecided "A2"]
        `shouldSatisfy` T.isInfixOf "### Evidence check: partly checked\n\nThe evidence map was not made in this run; the evidence for each criterion is left to the review."

    it "says the evidence check is partly done when the evidence map did not finish" $
      withMap (Just unfinished) [] [undecided "A1"]
        `shouldSatisfy` T.isInfixOf "### Evidence check: partly checked\n\nThe evidence map did not finish; criteria without a decision are left to the review."

    it "says over the gates what they show, and that none stops the review" $
      renderComment (review Open verdicts) (rechecked verdicts)
        `shouldSatisfy` T.isInfixOf
          "### Gates\n\nThese gates show where the milestone stands in the committee's process. Each gate reports a result. No gate stops the review.\n\n- `"

    it "says that a measurement with a cutoff runs no gates" $ do
      let measured = (review Open verdicts){reviewStart = start{startAsOf = Just at}, reviewChecks = (checks Open){checksGates = []}}
      renderComment measured (rechecked verdicts)
        `shouldSatisfy` T.isInfixOf "### Gates\n\nThe gates are not run for a measurement with a cutoff, since they read the issue as it is now.\n\n###"

    it "says of a measurement that it posts nothing, and of one with a cutoff, and of no other review, that web pages are read as they are now" $ do
      let said = T.isInfixOf "\n\nA web page is read as it is now, not as it was at the cutoff.\n\n" . (`renderComment` rechecked verdicts)
      said (review Open verdicts){reviewStart = start{startAsOf = Just at}} `shouldBe` True
      said (review Open verdicts) `shouldBe` False
      let measured cutoff = filter (/= "") (notices (review Open []){reviewStart = start{startRun = (startRun start){runMode = Measure}, startAsOf = cutoff}})
          posting = "This is a measurement run: every criterion is checked, nothing is posted and the board is not changed."
      map measured [Nothing, Just at] `shouldBe` [[posting], [posting, "A web page is read as it is now, not as it was at the cutoff."]]

    it "writes a gate line" $ do
      body `shouldSatisfy` T.isInfixOf "**Gate one**"
      body `shouldSatisfy` T.isInfixOf "Pass"

    it "counts the failed checks in their heading, and folds the others under their own counts" $ do
      let checked status subject = Check{checkRule = "MS-LICENSE", checkStatus = status, checkSubject = subject, checkDetail = "the check ran", checkSeverity = Minor, checkUrl = Nothing, checkLine = Nothing, checkCode = Nothing, checkAtGuess = False, checkTests = Nothing, checkPackage = Nothing}
          withChecks found = renderComment (review Open []){reviewChecks = (checks Open){checksChecks = found}} (rechecked [])
          shown = withChecks [checked Fail "acme/cli", checked Unverified "acme/app", checked Pass "acme/lib", checked Pass "acme/sdk"]
      shown `shouldSatisfy` T.isInfixOf "### Findings from the code checks (1)\n"
      shown `shouldSatisfy` T.isInfixOf "<details><summary>Checks that neither passed nor failed (1)</summary>\n"
      shown `shouldSatisfy` T.isInfixOf "<details><summary>Passed checks (2)</summary>\n"
      withChecks [] `shouldSatisfy` (not . T.isInfixOf "<details>")

    it "says once, over the passed checks, that a check which says that a link opens did not look at the page, and says it only where one does" $ do
      let page name = check Map.empty "MS-EVIDENCE" Pass ("https://docs.example.org/" <> name)
          withChecks found = renderComment (review Open []){reviewChecks = (checks Open){checksChecks = found}} (rechecked [])
          note = "`link opens` says only that the address answered: the check did not look at what the page shows."
          shown = withChecks [page "guide" "the page opens, but the review did not try out what runs there", page "faq" "link opens", page "api" "link opens"]
      shown `shouldSatisfy` T.isInfixOf ("<details><summary>Passed checks (3)</summary>\n\n" <> note <> "\n\n- `")
      T.count note shown `shouldBe` 1
      withChecks [page "guide" "the page opens, but the review did not try out what runs there"] `shouldSatisfy` (not . T.isInfixOf "link opens")

    it "states the test counts of a run" $ do
      body `shouldSatisfy` T.isInfixOf "2 passed"
      body `shouldSatisfy` T.isInfixOf "1 failed"
      body `shouldSatisfy` T.isInfixOf "1 skipped"
      body `shouldSatisfy` T.isInfixOf "1 more passed but only printed that they skipped their work"

    it "says above the runs whose they are and what exit 0 means" $
      body `shouldSatisfy` T.isInfixOf "### Runs\n\nThe review's own runs in its test environment, which does not provide Docker. The exit is that of the last command that ran, and 0 means that it reported no error.\n\n- `"

    it "gives the network, the exit and the log of a run that started" $
      body `shouldSatisfy` T.isInfixOf "`cargo test` on `example/repo` at `0123456789ab`, with no network: exit 0, 2 passed, 1 failed, 1 skipped, and 1 more passed but only printed that they skipped their work. Log: `a1.log`, sha256 `0123456789ab`, "

    it "says of a run that passed with its fetch that nothing was built or tested, and why" $
      withRun runRecord{recordCommand = "npm install", recordDetail = "the project has no build or test command that the review runs", recordNetwork = PackageSources, recordTests = Nothing}
        `shouldSatisfy` T.isInfixOf "`npm install` on `example/repo` at `0123456789ab`, in the step that fetches its dependencies, with access to approved package sources only: exit 0, nothing was built or tested; the project has no build or test command that the review runs. Log: "

    it "says why a run failed after its exit and counts, though its command exited 0" $
      withRun runRecord{recordStatus = Fail, recordDetail = "the delivered code did not compile: src/a.test.ts(34,7): error TS2722", recordTests = Just TestCounts{testsPassed = 5, testsFailed = 0, testsSkipped = 1, testsPrintedSkip = 0}}
        `shouldSatisfy` T.isInfixOf "with no network: exit 0, 5 passed, 1 skipped; failed: the delivered code did not compile: src/a.test.ts\\(34,7\\): error TS2722. Log: "

    it "says why a run could not be verified after its exit, in the host's words" $
      withRun runRecord{recordStatus = Unverified, recordDetail = "the run reached its time limit before it ended", recordExit = Just 124, recordTimedOut = True, recordTests = Nothing}
        `shouldSatisfy` T.isInfixOf "with no network: exit 124, timed out; could not be verified: the run reached its time limit before it ended. Log: "

    it "says why a run failed without the codes that colour a terminal's output in the log line the host quotes" $
      -- the host's cut fell inside the last code
      withRun runRecord{recordStatus = Fail, recordExit = Just 1, recordDetail = "the project's own tests failed: \ESC[1m\ESC[31m2 failed\ESC[39m\ESC[2"}
        `shouldSatisfy` T.isInfixOf "; failed: the project's own tests failed: 2 failed. Log: "

    it "cuts the reason a run failed at 800 characters, counted without the codes that colour it" $
      withRun runRecord{recordStatus = Fail, recordExit = Just 101, recordDetail = "\ESC[31m" <> T.replicate 900 "x" <> "\ESC[39m", recordTests = Nothing}
        `shouldSatisfy` T.isInfixOf ("with no network: exit 101; failed: " <> T.replicate 799 "x" <> "…. Log: ")

    it "says why a run did not run, in place of its network, exit and counts" $
      notRunBody "the repository has no readable go.mod at the delivered commit" runRecord
        `shouldSatisfy` T.isInfixOf "`cargo test` on `example/repo` at `0123456789ab`: not run: the repository has no readable go.mod at the delivered commit."

    it "keeps each run on one line and shows no hidden character, whatever the repository it names holds" $
      notRunBody "the review knows no delivered commit of this repository" runRecord{recordRepo = "x/y\x202E\n\n## A1: Met"}
        `shouldSatisfy` T.isInfixOf "on `x/y ## A1: Met` at `0123456789ab`: not run:"

    it "names no commit for a run on a repository the review did not deliver" $
      notRunBody "the review knows no delivered commit of this repository" runRecord{recordRepo = "other/repo at main", recordSha = ""}
        `shouldSatisfy` T.isInfixOf "`cargo test` on `other/repo at main`: not run: the review knows no delivered commit of this repository."

    it "names no command for a repository whose runs could not be planned" $
      notRunBody "its build files could not be read" runRecord{recordId = "unbuilt-1a2b3c4d", recordCommand = ""}
        `shouldSatisfy` T.isInfixOf "Run unbuilt-1a2b3c4d on `example/repo` at `0123456789ab`: not run: its build files could not be read."

    it "names what a requested run's step cites: a file's line with its path as code, the report, a later comment by its day, or the proposal" $ do
      let comment ident = ReportComment{reportId = ident, reportAuthor = "grantee-one", reportCreatedAt = at, reportEditedAt = Nothing, reportUrl = "", reportBody = "Run make demo."}
          reported = (checks Open){checksContext = (checksContext (checks Open)){contextDelivery = [comment 0], contextLater = [comment 7]}}
          followed step = renderComment (review Open verdicts){reviewChecks = reported, reviewInvestigate = Just (investigated step)} (rechecked verdicts)
      followed (TextAtRef "example/repo" "docs/`run`\n.md" 12 12)
        `shouldSatisfy` T.isInfixOf "at `0123456789ab`, citing `docs/'run' .md` line 12, with no network:"
      followed (TextAtRef "example/repo" "docs/guide.pdf" 12 12) `shouldSatisfy` T.isInfixOf "citing `docs/guide.pdf` line 12 of its text, with no network:"
      followed (ReportText 0 3 3) `shouldSatisfy` T.isInfixOf "at `0123456789ab`, citing the delivery report, with no network:"
      followed (ReportText 7 1 1) `shouldSatisfy` T.isInfixOf "at `0123456789ab`, citing the grantee's later comment of 2026-01-01, with no network:"
      followed (SpecText ProposalText 2 2) `shouldSatisfy` T.isInfixOf "at `0123456789ab`, citing the proposal, with no network:"

    it "keeps the disclaimer and the footer, and gives no overall label" $ do
      body `shouldSatisfy` T.isInfixOf ("> " <> disclaimer <> "\n> Model: `test-model`. Bot commit: `0123456789ab`.\n")
      body `shouldSatisfy` T.isInfixOf "To mark a line wrong"
      body `shouldSatisfy` (not . T.isInfixOf "Overall")

    it "shows what the proposal says of the milestone outside its lists, before the criteria that are not judged here" $ do
      proposing openProposal{proposalOutside = Just "A new user can run the *tool*."}
        `shouldSatisfy` T.isInfixOf "\n\nThe proposal says this outside its lists of criteria, so it is not judged here: A new user can run the \\*tool\\*.\n\nThe proposal sets these criteria"
      body `shouldSatisfy` (not . T.isInfixOf "outside its lists")

    it "names under the criteria those that the proposal sets for the whole grant, when it has any" $ do
      proposing openProposal{proposalGrant = ["A1", "A2"]}
        `shouldSatisfy` T.isInfixOf "\n\nThe proposal sets these criteria for the whole grant, so they apply here, at its last milestone: A1 and A2.\n\nThe proposal sets these criteria for another milestone, so they are not judged here:\n\n- D9"
      proposing openProposal `shouldSatisfy` (not . T.isInfixOf "so they apply here")
      proposing openProposal `shouldSatisfy` T.isInfixOf "\n\nThe proposal sets these criteria for another milestone or for the whole grant, so they are not judged here:\n\n- D9"

    it "says that no criterion is judged and why when none could be read, with each note ended as a sentence, and no such thing beside criteria" $ do
      let noted criteria =
            specification
              { specCriteria = criteria
              , specNotJudged = []
              , specNotes = ["The proposal's section for Milestone 1 has no list or table of criteria.", "proposals/acme.md was renamed to proposals/acme-sdk.md, so the text at its new path is read"]
              }
          commentOn spec' = renderComment (review Open []){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = spec'}}} (rechecked [])
      commentOn (noted [])
        `shouldSatisfy` T.isInfixOf "### Criteria\n\nNo criterion is judged. The proposal's section for Milestone 1 has no list or table of criteria. proposals/acme.md was renamed to proposals/acme-sdk.md, so the text at its new path is read.\n\n### Findings"
      commentOn (noted [criterion "A1" "The tool runs;"]) `shouldSatisfy` T.isInfixOf "### Criteria\n\n- `"

    it "lists the criteria not judged at this milestone" $
      body `shouldSatisfy` T.isInfixOf "so they are not judged here:\n\n- D9"

    it "shows a criterion of 200 characters whole and cuts a longer one at 300, whether it is judged here or not, and at 60 in the table on top" $ do
      let whole = T.replicate 200 "a"
          longer = T.replicate 301 "b"
          longSpec = specification{specCriteria = [criterion "A1" whole, criterion "A2" longer], specNotJudged = [longer]}
          longBody = renderComment (review Open []){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = longSpec}}} (rechecked [verdict "A2" Partly "Checked."])
      longBody `shouldSatisfy` T.isInfixOf ("**A1** " <> whole <> ": **No verdict**")
      longBody `shouldSatisfy` T.isInfixOf ("**A2** " <> T.replicate 299 "b" <> "…: **Partly met**")
      longBody `shouldSatisfy` T.isInfixOf ("| **A2** " <> T.replicate 59 "b" <> "… |\n")
      longBody `shouldSatisfy` T.isInfixOf ("\n- " <> T.replicate 299 "b" <> "…")

    it "shows each further line of a criterion that is not judged here as a point under it, cut by itself" $ do
      let pointed = specification{specNotJudged = ["A demo shows:\n" <> T.replicate 301 "b" <> "\nThe web UI.", "D9"]}
      renderComment (review Open []){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = pointed}}} (rechecked [])
        `shouldSatisfy` T.isInfixOf ("here:\n\n- A demo shows:\n  - " <> T.replicate 299 "b" <> "…\n  - The web UI.\n- D9\n")

    it "names the repositories the report links as code that the review did not check as delivered code, at most five" $ do
      let linked said = (checks Open){checksContext = (checksContext (checks Open)){contextDelivery = [report said], contextTargets = [target, target{targetRepo = "acme/docs"}]}}
          linkedBody said = renderComment ((review Open verdicts){reviewChecks = linked said}) (rechecked verdicts)
          others = ["https://github.com/other/" <> name | name <- ["a", "b", "c", "d", "e", "f"]]
      linkedBody "Delivered as https://github.com/acme/sdk/releases/tag/v1.0.0, used by https://github.com/other/toolkit/tree/main."
        `shouldSatisfy` T.isInfixOf " · Also linked, not checked as delivered code: `other/toolkit` · Started by"
      linkedBody "Delivered as https://github.com/acme/sdk/releases/tag/v1.0.0." `shouldSatisfy` (not . T.isInfixOf "Also linked")
      linkedBody (T.unwords (take 5 others))
        `shouldSatisfy` T.isInfixOf " · Also linked, not checked as delivered code: `other/a`, `other/b`, `other/c`, `other/d` and `other/e` · Started by"
      linkedBody (T.unwords others)
        `shouldSatisfy` T.isInfixOf " · Also linked, not checked as delivered code: `other/a`, `other/b`, `other/c`, `other/d`, `other/e` and 1 more · Started by"

    it "counts the linked pull requests of repositories that are neither delivered nor linked as code, each once, and names the repositories" $ do
      let linkedBody said = delivering [report said] [target] []
      linkedBody "Delivered in https://github.com/other/wallet/pull/7."
        `shouldSatisfy` T.isInfixOf " · Also linked: 1 pull request of `other/wallet`, whose code was not checked as delivered · Started by"
      linkedBody "https://github.com/other/wallet/pull/7 https://github.com/Other/wallet/pull/7/files https://github.com/other/wallet/pull/8 https://github.com/other/node/pull/7"
        `shouldSatisfy` T.isInfixOf " · Also linked: 3 pull requests of `other/wallet` and `other/node`, whose code was not checked as delivered · Started by"
      linkedBody "https://github.com/other/toolkit https://github.com/other/toolkit/pull/1 https://github.com/other/node/pull/7"
        `shouldSatisfy` T.isInfixOf " · Also linked, not checked as delivered code: `other/toolkit` · Also linked: 1 pull request of `other/node`, whose code was not checked as delivered · Started by"
      linkedBody "https://github.com/acme/sdk/pull/1 https://github.com/canton-foundation/canton-dev-fund/pull/2" `shouldSatisfy` (not . T.isInfixOf "Also linked")

    it "counts the linked pages of another kind, each once, of repositories that it does not name for their code or a pull request, and no issue, attached file, page outside a repository or page of the Fund's repository" $ do
      let linkedBody said = delivering [report said] [target] []
      linkedBody "It is in https://github.com/other/wallet/wiki."
        `shouldSatisfy` T.isInfixOf " · Also linked: 1 page of `other/wallet`, whose code was not checked as delivered · Started by"
      linkedBody "https://github.com/other/wallet/wiki https://github.com/other/wallet/wiki/ https://www.github.com/other/wallet/wiki#install https://github.com/other/wallet/discussions/7 https://github.com/other/node/wiki"
        `shouldSatisfy` T.isInfixOf " · Also linked: 3 pages of `other/wallet` and `other/node`, whose code was not checked as delivered · Started by"
      linkedBody "https://github.com/other/toolkit https://github.com/other/toolkit/wiki https://github.com/other/node/pull/7 https://github.com/Other/node/wiki"
        `shouldSatisfy` T.isInfixOf " · Also linked, not checked as delivered code: `other/toolkit` · Also linked: 1 pull request of `other/node`, whose code was not checked as delivered · Started by"
      linkedBody "https://github.com/acme/sdk/wiki https://github.com/canton-foundation/canton-dev-fund/wiki https://github.com/other/node/issues/3 https://github.com/user-attachments/assets/1"
        `shouldSatisfy` (not . T.isInfixOf "Also linked")
      linkedBody "https://github.com/orgs/other/projects/5 https://github.com/users/other/projects/2 https://github.com/apps/other-bot/installations/new https://github.com/marketplace/actions/other-lint"
        `shouldSatisfy` (not . T.isInfixOf "Also linked")

    it "gives in the header the day of the report that a guessed commit was taken by" $ do
      let (guessed, _) = guessedTarget Map.empty "acme/sdk" [] [] (Just (BranchHead "0123456789abcdef" (DefaultBranch (Just "main")) True True at))
          guessedHeader = renderComment (review Open verdicts){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextTargets = [guessed]}}} (rechecked verdicts)
      guessedHeader `shouldSatisfy` T.isInfixOf " · Delivered: `acme/sdk` at `0123456789ab` (head of the default branch main at the delivery report's last change on 2026-01-01, a guess) · Started by"

    it "says in the header why the code checks could not read a delivered repository, for each one they could not read, and links no address in the reason" $ do
      let docs = target{targetRepo = "acme/docs", targetHow = "head of the default branch", targetGuessed = True}
          delivered = (checksContext (checks Open)){contextTargets = [target, docs]}
          unreadBody problems = renderComment (review Open verdicts){reviewChecks = (checks Open){checksContext = delivered, checksUnread = problems}} (rechecked verdicts)
          noDocs = UnreadRepo{unreadRepo = "acme/docs", unreadWhy = "GitHub answered 404"}
          saysNoDocs = "`acme/docs` at `0123456789ab` (head of the default branch, a guess; the code checks could not read its code: GitHub answered 404) · Started by"
      unreadBody [noDocs]
        `shouldSatisfy` T.isInfixOf ("Delivered: `acme/sdk` at `0123456789ab` (release v1.0.0 named in the delivery report), " <> saysNoDocs)
      unreadBody [noDocs, UnreadRepo{unreadRepo = "acme/sdk", unreadWhy = "the archive is larger than the review reads"}]
        `shouldSatisfy` T.isInfixOf ("(release v1.0.0 named in the delivery report; the code checks could not read its code: the archive is larger than the review reads), " <> saysNoDocs)
      unreadBody [noDocs{unreadWhy = "could not read https://codeload.github.com/acme/docs/tar.gz/0123456789abcdef within 120 seconds"}]
        `shouldSatisfy` T.isInfixOf "its code: could not read https:\x200b//codeload.github.com/acme/docs/tar.gz/0123456789abcdef within 120 seconds) · Started by"

    it "lists a check that did not pass at the commit the bot took as delivered in a fold of its own, before the checks that neither passed nor failed" $ do
      let ci = (check Map.empty "MS-CI" Unverified "acme/sdk CI at 0123456789ab" "The project's own CI at 0123456789ab has 1 of 2 check runs not passing: build"){checkAtGuess = True}
          page = check Map.empty "MS-EVIDENCE" Unverified "https://docs.example.org/guide" "the page answered 503"
          guessedBody = renderComment ((review Open verdicts){reviewChecks = (checks Open){checksChecks = [page, ci]}}) (rechecked verdicts)
      guessedBody `shouldSatisfy` T.isInfixOf "<details><summary>Checks that did not pass at the commit the bot took as delivered (1)</summary>"
      guessedBody `shouldSatisfy` T.isInfixOf "not passing: build. MS-CI, a tool rule\n\n</details>\n\n<details><summary>Checks that neither passed nor failed (1)</summary>"

    it "ends each group of findings with a blank line, which keeps the next group's heading out of the list above it" $ do
      let finding severity repo = (check Map.empty "MS-REF" Fail repo (repo <> " has no tag v1")){checkSeverity = severity}
          foundBody = renderComment ((review Open verdicts){reviewChecks = (checks Open){checksChecks = [finding Minor "acme/cli", finding Major "acme/sdk"]}}) (rechecked verdicts)
      foundBody `shouldSatisfy` T.isInfixOf " acme/sdk has no tag v1. MS-REF, a tool rule\n\n**Minor**\n\n- `"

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

    it "names the authors of a report that a /verify linked to the grant, in any letter case, when the review reads only theirs" $ do
      let byOutsider = (report "Delivered."){reportAuthor = "outsider"}
          linked = start{startState = (emptyState 12){stateLinked = ["Outsider"]}}
          reading delivery = renderComment (review Open verdicts){reviewStart = linked, reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextDelivery = delivery}}} (rechecked verdicts)
      reading [byOutsider] `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Report by `outsider`, linked to the grant with `/verify` · Delivered: "
      reading [byOutsider{reportAuthor = "grantee-one"}, byOutsider] `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Delivered: "
      reading [] `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Delivered: "

    it "says that a report by an account not linked to the grant was not read, and how a listed reviewer links it, with no mention" $ do
      let unlinkedBody = unread ["outsider"]
      unlinkedBody `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Report by `outsider`, not linked to the grant, not read · Delivered: "
      unlinkedBody
        `shouldSatisfy` T.isInfixOf
          "### Evidence check: report not linked to the grant\n\nA delivery report by `outsider` was found. This account is not linked to the grant. \
          \A listed reviewer or the milestone's champion can link it and start the review with `/verify @outsider`. \
          \An entry in `.github/dev-fund-reviewer/grantees.yml` links it for every milestone of the grant whose issue names the merged proposal.\n"
      unlinkedBody
        `shouldSatisfy` T.isInfixOf
          "**Delivery report.** none found from an account linked to the grant; report by `outsider`, not linked to the grant, not read. MS-DELIVERY, a tool rule"
      checkPublish 12 [] unlinkedBody Nothing `shouldBe` []

    it "gives each account not linked to the grant its own line in the evidence check" $
      unread ["outsider", "other"]
        `shouldSatisfy` T.isInfixOf " whose issue names the merged proposal.\nA delivery report by `other` was found. "

    it "names a listed reviewer alone as the one who can use /verify when the bot knows no champion" $ do
      let championless reviewed = renderComment reviewed{reviewStart = start{startChampions = []}} (rechecked verdicts)
      championless (unreadReview ["outsider"])
        `shouldSatisfy` T.isInfixOf " A listed reviewer can link it and start the review with `/verify @outsider`. An entry in "
      championless (review Open verdicts){reviewChecks = (checks Open){checksUnlinkedCommenters = ["outsider"]}, reviewEvidence = Just noReport}
        `shouldSatisfy` T.isInfixOf " a listed reviewer can link its author to the grant and start the review with `/verify @login`.\n"
      championless (review Open verdicts)
        `shouldSatisfy` T.isInfixOf " A listed reviewer can continue the review without these with `/verify`.\n"

    it "says that no report was found, and neither names an account nor how to link one, when nobody posted one or a comment with a link" $ do
      unread [] `shouldSatisfy` T.isInfixOf "Issue 12 · Milestone 1 · Delivered: "
      unread []
        `shouldSatisfy` T.isInfixOf "### Evidence check: no delivery report\n\nNo delivery report was found on this issue, so there is no evidence to check yet.\n"
      unread [] `shouldSatisfy` T.isInfixOf "**Delivery report.** none found. MS-DELIVERY, a tool rule"
      checkPublish 12 [] (unread []) Nothing `shouldBe` []

    it "counts the grantee's comments without a link or a picture and links the last when nobody posted a report, and not beside a report by an account not linked to the grant" $ do
      let posted reporters bare = unreadWith reporters (\found -> found{checksBareComments = bare})
          address = "https://github.com/acme/fund/issues/12#issuecomment-7"
          newer = "https://github.com/acme/fund/issues/12#issuecomment-9"
      posted [] [address]
        `shouldSatisfy` T.isInfixOf " no evidence to check yet. The grantee posted [1 comment](<https://github.com/acme/fund/issues/12#issuecomment-7>) without a link or a picture, which the review did not read as a report.\n"
      posted [] [address, newer]
        `shouldSatisfy` T.isInfixOf " The grantee posted [2 comments](<https://github.com/acme/fund/issues/12#issuecomment-9>) without a link or a picture, which "
      let bared = unreadReview []
          posting = bared{reviewChecks = (reviewChecks bared){checksBareComments = [address, newer]}}
      linkProblems (allowedLinks posting (rechecked verdicts)) (posted [] [address, newer]) `shouldBe` []
      posted ["outsider"] [address] `shouldBe` unread ["outsider"]
      unreadWith [] (\found -> found{checksBareComments = [address], checksUnlinkedCommenters = ["outsider"]})
        `shouldSatisfy` T.isInfixOf " which the review did not read as a report. The review did not read what `outsider` posted "

    it "names the accounts not linked to the grant whose comments with a link it did not read, five at most and how many more, with no mention, and none beside a report by such an account" $ do
      let commented reporters accounts = unreadWith reporters (\found -> found{checksUnlinkedCommenters = accounts})
      commented [] ["outsider"]
        `shouldSatisfy` T.isInfixOf
          "### Evidence check: no delivery report\n\nNo delivery report was found on this issue, so there is no evidence to check yet. \
          \The review did not read what `outsider` posted with a link or a picture, because this account is not linked to the grant. When a comment with a link or a picture is the delivery, \
          \a listed reviewer or the milestone's champion can link its author to the grant and start the review with `/verify @login`.\n"
      commented [] ["outsider", "other"]
        `shouldSatisfy` T.isInfixOf " what `outsider` and `other` posted with a link or a picture, because these accounts are not linked to the grant. "
      commented [] ["one", "two", "three", "four", "five", "six", "seven"]
        `shouldSatisfy` T.isInfixOf " what `one`, `two`, `three`, `four`, `five` and 2 more posted with a link or a picture, "
      commented ["outsider"] ["outsider", "other"] `shouldBe` unread ["outsider"]
      checkPublish 12 [] (commented [] ["outsider", "other"]) Nothing `shouldBe` []

    it "says of a listed reviewer and a champion who posted a comment with a link that /verify links neither, and where the account of one who delivered is named" $ do
      let unreported = unreadReview []
          commented accounts = renderComment unreported{reviewStart = start{startReviewers = ["listed"]}, reviewChecks = (reviewChecks unreported){checksUnlinkedCommenters = accounts}} (rechecked verdicts)
          linking = " and start the review with `/verify @login`."
          named accounts =
            " The command `/verify @login` links no listed reviewer and no champion to the grant. When the delivery is what "
              <> accounts
              <> " posted with a link or a picture, Foundation staff name the account for this grant in `.github/dev-fund-reviewer/grantees.yml` first, under the grant's merged proposal, which this issue has to name. After that, a listed reviewer or the milestone's champion can start the review with `/verify`.\n"
      commented ["listed"] `shouldSatisfy` T.isInfixOf ("there is no evidence to check yet." <> named "`listed`")
      commented ["listed", "outsider", "champ-one"] `shouldSatisfy` T.isInfixOf (linking <> named "`listed` and `champ-one`")
      commented ["listed", "outsider"] `shouldSatisfy` T.isInfixOf " what `outsider` posted with a link or a picture, because this account is not linked to the grant. "
      commented ["outsider"] `shouldSatisfy` T.isInfixOf (linking <> "\n")
      checkPublish 12 [] (withState (emptyState 12) (commented ["listed", "champ-one"])) Nothing `shouldBe` []

    it "starts with each verdict and its criteria, those that need a look first and with their first words, one on each line, then the evidence check and the count of findings" $ do
      let failed = delivering [report "Delivered."] [target] [check Map.empty "MS-SPEC" Fail "Deliverables" "The proposal lists none."]
      failed
        `shouldSatisfy` T.isInfixOf
          "\n| Verdict | Criteria |\n|---|---|\n| Heads-up | **A2** Errors are explained |\n| Met | A1 |\n\nEvidence check: incomplete · 1 finding from the code checks\n\n### Gates\n"
      let judged = [verdict ident kind "Checked." | (ident, kind) <- [("A1", Met), ("A2", CannotVerify), ("A3", Met), ("A4", HeadsUp), ("A5", Partly), ("A6", NotMet), ("A7", Partly)]]
          listed = specification{specCriteria = [criterion (verdictItem v) "The tool runs." | v <- judged]}
      renderComment (review Open []){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = listed}}} (rechecked judged)
        `shouldSatisfy` T.isInfixOf "\n|---|---|\n| Not met | **A6** The tool runs |\n| Partly met | **A5** The tool runs<br>**A7** The tool runs |\n| Can't verify | **A2** The tool runs |\n| Heads-up | **A4** The tool runs |\n| Met | A1, A3 |\n\nEvidence check: incomplete\n\n### Gates\n"

    it "starts with no table when no criterion got a verdict, with the count of findings alone when there was no evidence check, and with no line when there was nothing to check either" $ do
      let none = (review Open []){reviewEvidence = Nothing}
      renderComment (review Open []) (rechecked []) `shouldSatisfy` T.isInfixOf "\n\nEvidence check: incomplete\n\n### Gates\n"
      forM_ [renderComment (review Open []) (rechecked []), renderComment none (rechecked [])] $ \without ->
        without `shouldSatisfy` (not . T.isInfixOf "| Verdict |")
      forM_ ["Evidence check", "\n\n\n"] $ \absent ->
        renderComment none (rechecked []) `shouldSatisfy` (not . T.isInfixOf absent)
      renderComment none{reviewChecks = (checks Open){checksChecks = [check Map.empty "MS-SPEC" Fail "Deliverables" "The proposal lists none."]}} (rechecked [])
        `shouldSatisfy` T.isInfixOf "\n\n1 finding from the code checks\n\n### Gates\n"

    it "says that what was delivered is not known and was not checked, with no count of findings, when there is no report or only one by an account not linked to the grant" $
      forM_ [unread [], unread ["outsider"]] $ \unreadBody -> do
        unreadBody `shouldSatisfy` T.isInfixOf " · Delivered: not known · Started by"
        unreadBody `shouldSatisfy` T.isInfixOf "\n### Findings from the code checks\n\nThe delivery was not checked, because no delivery report was read.\n"

    it "says that no repository was identified and what was not checked, with no count of findings, when a report was read that links no code" $ do
      let noCode = delivering [report "Delivered."] [] []
      noCode `shouldSatisfy` T.isInfixOf " · Delivered: no repository was identified · Started by"
      noCode `shouldSatisfy` T.isInfixOf ("\n### Findings from the code checks\n\n" <> noRepository)

    it "counts 0 findings when a repository was identified and no check failed" $ do
      let page = check Map.empty "MS-EVIDENCE" Unverified "https://docs.example.org/guide" "the page answered 503"
          found = delivering [report "Delivered."] [target]
      found [page] `shouldSatisfy` T.isInfixOf "\n### Findings from the code checks (0)\n\nNo findings.\n"
      found [] `shouldSatisfy` T.isInfixOf "\n### Findings from the code checks (0)\n\nNo failed checks.\n"
      found [] `shouldSatisfy` T.isInfixOf "\n\nEvidence check: incomplete · 0 findings from the code checks\n\n### Gates\n"

    it "gives a check no line in its fold where an ask of the evidence check has the same words, and no fold when it is the only one" $ do
      let asked = check Map.empty "MS-FILES" Unverified "1 path missing" "The report does not link it."
          page = check Map.empty "MS-EVIDENCE" Unverified "https://docs.example.org/guide" "the page answered 503"
          found = delivering [report "Delivered."] [target]
      found [asked, page] `shouldSatisfy` T.isInfixOf "<details><summary>Checks that neither passed nor failed (1)</summary>\n"
      found [asked] `shouldSatisfy` T.isInfixOf "\n### Findings from the code checks (0)\n\nNo findings.\n"
      found [asked] `shouldSatisfy` (not . T.isInfixOf "Checks that neither passed nor failed")

    it "counts the checks that did not pass at a commit the bot guessed behind the findings, not among them" $ do
      let guessed rule = (check Map.empty rule Unverified "acme/sdk at 0123456789ab" "The build failed."){checkAtGuess = True}
          found = delivering [report "Delivered."] [target{targetGuessed = True}]
      found [guessed "MS-CI"]
        `shouldSatisfy` T.isInfixOf "\n\nEvidence check: incomplete · 0 findings from the code checks · 1 check did not pass at a commit the bot guessed\n\n### Gates\n"
      found [guessed "MS-CI", guessed "MS-FILES", check Map.empty "MS-SPEC" Fail "Deliverables" "The proposal lists none."]
        `shouldSatisfy` T.isInfixOf " · 1 finding from the code checks · 2 checks did not pass at a commit the bot guessed\n\n### Gates\n"

    it "counts and lists a failed check, after what was not checked when no report was read or no repository was identified" $ do
      let failedBody reports targets = delivering reports targets [check Map.empty "MS-SPEC" Fail "Deliverables" "The proposal lists none."]
          sectionWith gap = "\n### Findings from the code checks (1)\n\n" <> gap <> "**Minor**\n\n- `"
      failedBody [] [] `shouldSatisfy` T.isInfixOf (sectionWith "The delivery was not checked, because no delivery report was read.\n\n")
      failedBody [report "Delivered."] [] `shouldSatisfy` T.isInfixOf (sectionWith (noRepository <> "\n"))
      failedBody [report "Delivered."] [target] `shouldSatisfy` T.isInfixOf (sectionWith "")
      failedBody [report "Delivered."] [target] `shouldSatisfy` T.isInfixOf "` The proposal lists none. MS-SPEC, a tool rule"

    it "shows a backquote in the detail of any check but the delivery check as text" $ do
      let named = map (\c -> c{checkRule = "MS-NAMES", checkSubject = "Settings", checkDetail = "The README tells users to set `TOKEN`"}) (deliveryCheck [] [])
          namedBody = renderComment (review Open verdicts){reviewChecks = (checks Open){checksChecks = named}} (rechecked verdicts)
      namedBody `shouldSatisfy` T.isInfixOf "**Settings.** The README tells users to set \\`TOKEN\\`. MS-NAMES, a tool rule"

    it "says a closed issue is retrospective, and tags nobody" $ do
      let closedBody = renderComment (review Closed [verdict "A1" Met "The README shows the command."]) (rechecked [verdict "A1" Met "The README shows the command."])
          note = "This issue is closed, so this review is retrospective: it tags nobody and leaves the board as it is."
      closedBody `shouldSatisfy` T.isInfixOf note
      T.count "@champ-one" closedBody `shouldBe` 0
      notices (review Closed []) `shouldSatisfy` elem note

    it "says that the review built and tested nothing of the delivered code when the test host gave no result, and says once why a refused result was not used" $ do
      let assessed = AssessArtifact{assessAssessment = Nothing, assessAiSkipped = Nothing, assessSandboxRefused = Just "The test host gave no result.", assessSpend = memptySpend}
      notices (review Open []){reviewResult = Nothing, reviewAssess = Just assessed}
        `shouldSatisfy` elem "The test host gave no result. This review built and tested nothing of the delivered code."
      let refused = Just "it was made for another review"
      notices (review Open []){reviewResult = Nothing, reviewSandboxNote = refused, reviewAssess = Just assessed{assessSandboxRefused = refused}}
        `shouldBe` ["The test host's result was not used: it was made for another review.", ""]

    it "says once how to start a new review after one whose AI review stopped early or did not run, whose test host's result is missing or was not used, or both" $ do
      let reported = (checks Open){checksContext = (checksContext (checks Open)){contextDelivery = [report "Delivered."]}}
          made stopped note = AssessArtifact{assessAssessment = Just (assessment []){assessmentStopped = stopped}, assessAiSkipped = Nothing, assessSandboxRefused = note, assessSpend = memptySpend}
          noticesIn reviewed = filter (/= "") (notices reviewed{reviewChecks = reported})
          noticesOf stopped note = noticesIn (review Open []){reviewAssess = Just (made stopped note)}
          noResult = "The test host gave no result."
          early = "The AI review stopped early (time limit). A criterion it did not reach is Can't verify."
          untested = noResult <> " This review built and tested nothing of the delivered code."
          again = "The bot starts a new review when the grantee posts or edits a delivery report, or on `/verify`."
      noticesOf (Just "time limit") (Just noResult) `shouldBe` [early, untested, again]
      noticesOf (Just "time limit") Nothing `shouldBe` [early, again]
      noticesOf Nothing (Just noResult) `shouldBe` [untested, again]
      noticesOf Nothing Nothing `shouldBe` []
      let skipped = (made Nothing (Just noResult)){assessAssessment = Nothing, assessAiSkipped = Just "no model credentials"}
      noticesIn (review Open []){reviewAssess = Just skipped}
        `shouldBe` ["The AI review did not run (no model credentials), so no criterion has a verdict.", untested, again]
      noticesIn (review Open []){reviewSandboxNote = Just "it was made for another review"}
        `shouldBe` ["The test host's result was not used: it was made for another review.", again]

  describe "amountNotice" $ do
    let proposed = openProposal{proposalText = "| M1 | 500,000 CC | 40,000 CC |\n| M1, the audit | 80,000 CC |\n| M2 | 300,000 CC |"}
        reviewed said = (review Open []){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = specification{specProposal = Just proposed}, contextDelivery = [report said]}}}
        noticeOf = amountNotice . checksContext . reviewChecks . reviewed
        page line = "https://github.com/canton-foundation/canton-dev-fund/blob/abc123/proposals/acme.md?plain=1#L" <> line <> "-L" <> line

    it "gives the report's amounts and each that the proposal sets for the milestone, with the line of the report and those of the proposal" $
      noticeOf "Delivered.\nFunding: 650,000 CC and 90,000 CC"
        `shouldBe` Just
          ( "The delivery report gives 650,000 CC and 90,000 CC on a line about funding or payment, and the proposal sets 500,000 CC, 40,000 CC and 80,000 CC for this milestone."
          , [("line 2 of the delivery report", Just "https://example.test/issues/12#issuecomment-5"), ("line 1 of the proposal", Just (page "1")), ("line 2 of the proposal", Just (page "2"))]
          )

    it "names the first eight amounts of a line and how many more it gives, so that no line of the report takes the room of the verdicts" $
      fst <$> noticeOf ("Payments: " <> T.unwords [T.pack (show (n :: Int)) <> " CC" | n <- [10_001 .. 10_010]])
        `shouldSatisfy` any (T.isPrefixOf "The delivery report gives 10001 CC, 10002 CC, 10003 CC, 10004 CC, 10005 CC, 10006 CC, 10007 CC, 10008 CC and 2 more on a line ")

    it "stands under the header with a link to each line, which the posting policy allows, and is not there when the amounts agree" $ do
      let asking = reviewed "Funding: 650,000 CC"
          body = wholeComment asking (rechecked [])
      body
        `shouldSatisfy` T.isInfixOf
          ( "\n\nThe delivery report gives 650,000 CC on a line about funding or payment, and the proposal sets 500,000 CC, 40,000 CC and 80,000 CC for this milestone."
              <> " Sources: [line 1 of the delivery report](<https://example.test/issues/12#issuecomment-5>); [line 1 of the proposal](<"
              <> page "1"
              <> ">); [line 2 of the proposal](<"
              <> page "2"
              <> ">).\n\n"
          )
      linkProblems (allowedLinks asking (rechecked [])) body `shouldBe` []
      noticeOf "Funding: 500,000 CC" `shouldBe` Nothing

  describe "outsideWords" $ do
    let ref repo why = (check Map.empty "MS-REF" Unverified repo "The words of the check."){checkCode = why}
        unnamed repo = ref repo (Just Unnamed)
        license = check Map.empty "MS-LICENSE" Pass "acme/sdk" "GitHub reads it as MIT."
        fact repos ids = " The code checks found in the delivery report no tag, release or commit that " <> repos <> " had by the time of the report (see " <> ids <> ")."

    it "ends words on a tag or a release with the check of each repository, when none found a tag, a release or a commit in the report" $ do
      let ident = "`" <> findingId (unnamed "acme/sdk") <> "`"
          both = ident <> " and `" <> findingId (unnamed "acme/cli") <> "`"
      map (outsideWords [license, unnamed "acme/sdk"]) ["M1 ends with a tag", "M1 is a tagged version.", "Tags mark each milestone."]
        `shouldBe` ["M1 ends with a tag." <> fact "acme/sdk" ident, "M1 is a tagged version." <> fact "acme/sdk" ident, "Tags mark each milestone." <> fact "acme/sdk" ident]
      outsideWords [unnamed "acme/sdk", unnamed "acme/cli"] "Each milestone is a release." `shouldBe` "Each milestone is a release." <> fact "acme/sdk and acme/cli" both
      -- the comment gives them with the checks of the review
      let proposed = specification{specProposal = Just openProposal{proposalOutside = Just "M1 ends with a tag."}}
          found = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = proposed}, checksChecks = [unnamed "acme/sdk"]}
      renderComment (review Open []){reviewChecks = found} (rechecked [])
        `shouldSatisfy` T.isInfixOf ("so it is not judged here: M1 ends with a tag." <> fact "acme/sdk" ident)

    it "gives the words alone when a check found one, when no check looked, and when the words that are shown name no tag" $ do
      map (`outsideWords` "M1 ends with a tag") [[unnamed "acme/sdk", ref "acme/cli" Nothing], [license]] `shouldBe` replicate 2 "M1 ends with a tag"
      map (outsideWords [unnamed "acme/sdk"]) ["A user can run the *tool*.", T.replicate 600 "a" <> " tag"]
        `shouldBe` ["A user can run the \\*tool\\*.", T.replicate 599 "a" <> "…"]

  describe "namedCriterion" $ do
    it "gives a criterion's id and its text without the marks that end it, shown as text and at most as long as asked" $
      map (namedCriterion specification 20) [criterion "A1" "Use a | b of <img>;", criterion "A2" (T.replicate 21 "a")]
        `shouldBe` ["**A1** Use a \\| b of &lt;img&gt;", "**A2** " <> T.replicate 19 "a" <> "…"]

    it "names after one that ends in a colon the criteria it is the condition over, which are those of the list right under it in the proposal" $ do
      let condition = criterion "A1" "Demonstrated on DevNet:"
          text = "**Acceptance Criteria.** Demonstrated on DevNet:\n\n- The pool.\n- The vault.\n- The relay.\n\nAlso:\n\n- The guide."
          leading others = specification{specCriteria = condition : [(criterion ident "Works."){criterionLine = line} | (ident, line) <- others], specProposal = Just openProposal{proposalText = text}}
          named others = namedCriterion (leading others) 60 condition
          reviewed = (review Open []){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = leading [("A2", 3)]}}}
      named [("A2", 3), ("A3", 4), ("A4", 5), ("A5", 9)] `shouldBe` "**A1** Demonstrated on DevNet (the condition over A2 to A4)"
      named [("A2", 3), ("A3", 9)] `shouldBe` "**A1** Demonstrated on DevNet (the condition over A2)"
      named [("A2", 9)] `shouldBe` "**A1** Demonstrated on DevNet"
      named [("A2", 3), ("A3", 4)] `shouldBe` "**A1** Demonstrated on DevNet (the condition over A2 and A3)"
      named [("A2", 3), ("A3", 9), ("A4", 4), ("A5", 5)] `shouldBe` "**A1** Demonstrated on DevNet (the condition over A2, A4 and A5)"
      namedCriterion (leading [("A2", 3)]) 60 condition{criterionText = "Demonstrated on DevNet."} `shouldBe` "**A1** Demonstrated on DevNet"
      -- one read from the issue's body has no proposal to look in
      namedCriterion (leading [("A2", 3)]){specProposal = Nothing} 60 condition `shouldBe` "**A1** Demonstrated on DevNet"
      -- GitHub does not show the note, so for a reader the list stands right under the criterion
      let noted = "**Acceptance Criteria.** Demonstrated on DevNet:\n\n<!-- a note -->\n\n- The pool."
      namedCriterion (leading [("A2", 5)]){specProposal = Just openProposal{proposalText = noted}} 60 condition `shouldBe` "**A1** Demonstrated on DevNet (the condition over A2)"
      -- in the table on top and in the criterion's own line
      T.count "DevNet (the condition over A2)" (renderComment reviewed (rechecked [verdict "A1" Partly "Only the pool runs there."])) `shouldBe` 2

  describe "listedChecks" $ do
    let guide = check Map.empty "MS-EVIDENCE" Unverified "https://github.com/acme/sdk/blob/main/guide.md" "The delivery report names this path, which is not in acme/sdk at 0123456789ab."
        paths = check Map.empty "MS-FILES" Unverified "1 path missing" "The delivery report names a.md, which is not in acme/sdk at 0123456789ab."
        guideAsked = checkSubject guide <> ": " <> checkDetail guide
        -- the checks with a line beside an item of the evidence check in this state, for this reason
        beside state why = listedChecks (Just (deciding Nothing [CheckedItem{checkedId = "EC-03", checkedTitle = "The named files", checkedState = state, checkedBlocks = False, checkedWhy = Just why, checkedAsk = "Commit them."}] []))

    it "leaves out a check whose words an ask gives, also an ask that can't be verified, and no check of the same words on another address" $ do
      let faq = guide{checkSubject = "https://github.com/acme/sdk/blob/main/faq.md"}
      beside Missing guideAsked [guide, faq, paths] `shouldBe` [faq, paths]
      beside Missing (checkDetail paths) [guide, paths] `shouldBe` [guide]
      beside CantVerify guideAsked [guide, paths] `shouldBe` [paths]

    it "leaves out each check whose address an ask names beside others with the same cause, and keeps one that the ask only counts, one with another cause and one whose address only starts a longer one" $ do
      let pull number = guide{checkSubject = "https://github.com/acme/sdk/pull/" <> number, checkDetail = "GitHub does not show this repository; it may be private."}
          refused = (pull "78"){checkDetail = "the page answered 503"}
          asked = "https://github.com/acme/sdk/pull/12, https://github.com/acme/sdk/pull/34, https://github.com/acme/sdk/pull/78 and 1 more link: GitHub does not show this repository; it may be private."
      beside Missing asked [pull "12", pull "34", pull "56", refused, pull "1"] `shouldBe` [pull "56", refused, pull "1"]

    it "keeps every finding, a check whose words only an undecided item gives, and every check when there was no evidence check" $ do
      let failed = guide{checkStatus = Fail}
      beside Missing guideAsked [failed] `shouldBe` [failed]
      beside NotDecided guideAsked [guide] `shouldBe` [guide]
      listedChecks Nothing [guide, paths] `shouldBe` [guide, paths]

  describe "guessedChecks" $
    it "holds the checks that did not pass at a commit the bot guessed, not those that passed there or stayed undecided elsewhere, nor one whose words an ask gives" $ do
      let made rule status atGuess = (check Map.empty rule status "acme/sdk" "The build failed."){checkAtGuess = atGuess}
          found = [made "MS-CI" Unverified True, made "MS-LICENSE" Pass True, made "MS-FILES" Unverified False]
          asked = CheckedItem{checkedId = "EC-G2", checkedTitle = "Evidence", checkedState = Missing, checkedBlocks = True, checkedWhy = Just "acme/sdk: The build failed.", checkedAsk = "Give a passing build."}
          reviewed items = (review Open []){reviewChecks = (checks Open){checksChecks = found}, reviewEvidence = Just (deciding Nothing items [])}
      map checkRule (guessedChecks (reviewed [])) `shouldBe` ["MS-CI"]
      guessedChecks (reviewed [asked]) `shouldBe` []

  describe "checkWords" $ do
    it "names the address a check is about as code, in a finding as in a fold, on one line and at most 300 characters long" $ do
      let line status address = checkWords (check Map.empty "MS-EVIDENCE" status address "the page answered 404")
          named address = "**`" <> address <> "`.** the page answered 404. MS-EVIDENCE, a tool rule"
      forM_ [Fail, Unverified, Pass] $ \status -> line status "HTTP://acme.example/a_b" `shouldBe` named "HTTP://acme.example/a_b"
      line Fail "https://acme.example/\n\n# a" `shouldBe` named "https://acme.example/ # a"
      line Fail ("https://acme.example/" <> T.replicate 300 "a") `shouldBe` named ("https://acme.example/" <> T.replicate 278 "a" <> "…")

    it "names the repository of a finding on its CI or on the settings its README names, whose words leave it out, and of no other finding" $
      [checkWords (check Map.empty rule Fail "acme/sdk" "The words of the finding.") | rule <- ["MS-CI", "MS-NAMES", "MS-REF"]]
        `shouldBe` ["**acme/sdk.** The words of the finding. MS-CI, a tool rule", "**acme/sdk.** The words of the finding. MS-NAMES, a tool rule", "The words of the finding. MS-REF, a tool rule"]

    it "links the page where a reader can see what a check found, and shows the address a check is about as code alone" $ do
      let page = "https://github.com/acme/sdk/blob/abc123/LICENSE"
          line status subject = checkWords (check Map.empty "MS-LICENSE" status subject "GitHub reads it as MIT."){checkUrl = Just page}
          linked = "GitHub reads it as MIT. Sources: [acme/sdk](<" <> page <> ">). MS-LICENSE, a tool rule"
      map (`line` "acme/sdk") [Fail, Unverified, Pass] `shouldBe` [linked, "**acme/sdk.** " <> linked, "**acme/sdk.** " <> linked]
      map (`line` page) [Fail, Unverified, Pass] `shouldBe` replicate 3 ("**`" <> page <> "`.** GitHub reads it as MIT. MS-LICENSE, a tool rule")
      checkWords (check Map.empty "MS-CI" Fail "acme/sdk" "The build fails."){checkUrl = Just page}
        `shouldBe` ("**acme/sdk.** The build fails. Sources: [acme/sdk](<" <> page <> ">). MS-CI, a tool rule")
      map checkWords (deliveryCheck [] [report "Delivered."])
        `shouldBe` ["**Delivery report.** 1 delivery comment by grantee-one, first on 2026-01-01. Sources: [Delivery report](<https://example.test/issues/12#issuecomment-5>). MS-DELIVERY, a tool rule"]

  describe "criteriaLines" $
    it "gives a criterion with no evidence its own line, and those with the same words one line, by the id of the first, that names each of them" $ do
      let found ident state = CriterionEvidence{criterionEvidenceItem = ident, criterionEvidenceState = state, criterionEvidenceWhy = Just "the report gives only a statement for it"}
          decided = (evidenceCompleteness evidence){completenessCriteria = [found "D1" NoEvidence, found "D2" NoEvidence, found "A1" NoEvidence, found "A2" HasEvidence]}
      criteriaLines (,) [criterion "D1" "An audit is done.", criterion "D2" "The SDK is released.", criterion "A1" "An audit is done.", criterion "A2" "An audit is done."] decided
        `shouldBe` [ ("EC-G2|D1", "D1 and A1, \"An audit is done.\": the report gives only a statement for it.")
                   , ("EC-G2|D2", "D2, \"The SDK is released.\": the report gives only a statement for it.")
                   ]

  describe "droppedWords" $ do
    let wordsOf reason cited = droppedWords (confirming [claim] []) DroppedAsk{droppedItem = "EC-12", droppedReason = reason, droppedClaims = cited}
        sources = "Sources: [README says it runs](<https://source.example/readme>)."

    it "gives why the report need not add an item as a sentence, with a name in backquotes as code, and the sources cited for it" $
      wordsOf "The docs are in `docs/` of <acme>" [claimId claim] `shouldBe` "The docs are in `docs/` of &lt;acme&gt;. " <> sources

    it "cuts the reason at 200 characters, and names the sources alone where an older build wrote none" $
      map (`wordsOf` [claimId claim]) [T.replicate 201 "a", ""] `shouldBe` [T.replicate 199 "a" <> "…. " <> sources, sources]

    it "says that a source changed in place of the reason where the second read did not confirm every claim" $ do
      let changed = "A source changed or could not be read again at the final check."
      map (wordsOf "The report gives it.") [["def456"], ["def456", claimId claim]] `shouldBe` [changed, changed <> " " <> sources]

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

    it "shows an address with <, > or a backslash as code, since Markdown would read another address back" $ do
      forM_ ["https://docs.example.org/a<b", "https://docs.example.org/a>b", "https://docs.example.org/a\\_b"] $ \address -> do
        let (body, _) = citing address
        checkPublish 12 [] body Nothing `shouldBe` []
        links body `shouldBe` []
        body `shouldSatisfy` T.isInfixOf ("`" <> address <> "`")

  describe "gateSources" $ do
    let page = "https://github.com/canton-foundation/canton-dev-fund/pull/9"
        pages = [GateLink{gateLinkUrl = page, gateLinkLabel = "proposal PR"}, GateLink{gateLinkUrl = "", gateLinkLabel = "board"}]
        gated = [gate{gateLinks = pages} | gate <- checksGates (checks Open)]

    it "gives the address of a page that a gate read, and names the board, which has none, in words" $
      concatMap gateSources gated `shouldBe` [("proposal PR", Just page), ("board", Nothing)]

    it "are what the gate's line links, and the posting policy allows them only when a gate of the review read them" $ do
      let unread = review Open []
          reviewed = unread{reviewChecks = (checks Open){checksGates = gated}}
          body = wholeComment reviewed (rechecked [])
      body `shouldSatisfy` T.isInfixOf ("The committee accepted the proposal. Sources: [proposal PR](<" <> page <> ">); board.\n")
      linkProblems (allowedLinks reviewed (rechecked [])) body `shouldBe` []
      linkProblems (allowedLinks unread (rechecked [])) body `shouldSatisfy` (not . null)

  describe "checkSources" $ do
    it "are none for a link that the report writes without its scheme" $
      concatMap (\address -> checkSources (check Map.empty "MS-EVIDENCE" Unverified address "The page could not be read."){checkUrl = Just address}) ["docs/guide.md", "github.com/acme/sdk"]
        `shouldBe` []

    it "are none for a link with a word before its address, since the page that answered may be anyone's" $
      checkSources (check Map.empty "MS-EVIDENCE" Pass "GET https://acme.example/demo" "link opens"){checkUrl = Just "https://other.example/page"}
        `shouldBe` []

    it "are what the check's line links, and the posting policy allows them only when a code check of the review names them" $ do
      let unread = review Open []
          page = "https://github.com/acme/sdk/blob/abc123/LICENSE"
          licensed = (check Map.empty "MS-LICENSE" Pass "acme/sdk" "GitHub reads it as MIT."){checkUrl = Just page}
          reviewed = unread{reviewChecks = (checks Open){checksChecks = [licensed, licensed{checkUrl = Just "https://www.npmjs.com/package/@acme/sdk/v/1.0.0"}]}}
          body = wholeComment reviewed (rechecked [])
      checkSources licensed `shouldBe` [("acme/sdk", Just page)]
      linkProblems (allowedLinks reviewed (rechecked [])) body `shouldBe` []
      linkProblems (allowedLinks unread (rechecked [])) body `shouldSatisfy` (not . null)
      -- a check about the address, such as one of a link in the report, allows no link to it
      linkProblems (allowedLinks unread{reviewChecks = (checks Open){checksChecks = [licensed{checkSubject = page}]}} (rechecked [])) body `shouldSatisfy` (not . null)

  describe "lineOfProposal" $
    it "names a line of the proposal by its number, with the address of that line" $
      lineOfProposal openProposal 4
        `shouldBe` ("line 4 of the proposal", Just "https://github.com/canton-foundation/canton-dev-fund/blob/abc123/proposals/acme.md?plain=1#L4-L4")

  describe "criterionSources" $ do
    let page = "https://github.com/canton-foundation/canton-dev-fund/blob/abc123/proposals/acme.md?plain=1#L7-L7"
        long = (criterion "A1" (T.replicate 301 "a")){criterionLine = 7}
        -- the second criterion is as long as a line shows one, without its full stop
        proposed = specification{specCriteria = [long, criterion "A2" (T.replicate 300 "b" <> ".")], specProposal = Just openProposal}
        reviewed = (review Open []){reviewChecks = (checks Open){checksContext = (checksContext (checks Open)){contextSpec = proposed}}}

    it "are the line of the proposal on which the criterion starts, and none for one read from the issue" $
      map (`criterionSources` long) [proposed, proposed{specSource = FromIssue "PR #12 has no section for Milestone 1"}, specification]
        `shouldBe` [[("line 7 of the proposal", Just page)], [], []]

    it "are what the line of a criterion links at its end when its text is cut, with a verdict or without, and the posting policy allows them" $ do
      let linked = " The whole criterion starts at [line 7 of the proposal](<" <> page <> ">).\n"
          confirmed = rechecked [verdict "A1" Partly "One part is missing."]
          body = wholeComment reviewed confirmed
      renderComment reviewed (rechecked []) `shouldSatisfy` T.isInfixOf ("…: **No verdict**." <> linked)
      body `shouldSatisfy` T.isInfixOf (" Sources: [README says it runs](<https://source.example/readme>)." <> linked)
      linkProblems (allowedLinks reviewed confirmed) body `shouldBe` []
      linkProblems (allowedLinks (review Open []) confirmed) body `shouldSatisfy` (not . null)

    it "are linked by no line of a criterion shown whole, nor where a claim of the verdict cites that line of the proposal" $ do
      let linksAfter input = T.count "The whole criterion" (renderComment reviewed (confirming [claim{claimInput = input}] [verdict "A1" Met "The guide shows it."]))
      map linksAfter [SpecText ProposalText 6 8, SpecText ProposalText 8 9, SpecText IssueBody 7 7] `shouldBe` [0, 1, 1]

  describe "a claim that the review could not verify" $
    it "names its reason in words, without the reason's code or the searches" $ do
      let lacking = claim{claimId = "c0ffee", claimInput = NotVerifiable LocalnetLacks ["s2"], claimStanding = Unverifiable, claimSummary = "not verifiable: LOCALNET_LACKS after s2", claimSources = []}
          verdicts = [(verdict "A1" CannotVerify "The PoC needs an identity provider."){verdictClaims = [claimId lacking]}]
          confirmed = confirming [lacking] verdicts
          body = renderComment (review Open verdicts) confirmed
      body `shouldSatisfy` T.isInfixOf "Sources: not verifiable: the review's LocalNet lacks what the step needs."
      body `shouldSatisfy` (not . T.isInfixOf "LACKS")
      body `shouldSatisfy` (not . T.isInfixOf "after s2")
      let wordsFor reason = sourceWords (numberedSources (confirming [lacking{claimInput = NotVerifiable reason []}] []) [claimId lacking])
      wordsFor PrivateRepository `shouldBe` "not verifiable: no repository that the review can read"
      wordsFor NeedsBrowser `shouldBe` "not verifiable: only a person with a browser can read or watch it"

  describe "the fold of what the sources say" $ do
    let saying ident summary quote = claim{claimId = ident, claimSummary = summary, claimQuote = Just quote}

    it "quotes each cited claim once, after the runs, as text that opens no fence, link or mention" $ do
      let quoted = claim{claimQuote = Just "```\n/verify @someone [the docs](https://evil.example)"}
          verdicts = [verdict "A1" Met "The README shows the command.", verdict "A2" Met "The README says it again."]
          confirmed = confirming [quoted] verdicts
          body = wholeComment (review Open verdicts) confirmed
          fromRuns = snd (T.breakOn "### Runs" body)
      T.count "<details><summary>What the sources say</summary>" fromRuns `shouldBe` 1
      fromRuns `shouldSatisfy` T.isInfixOf "- **A1**, **A2** [README says it runs](<https://source.example/readme>): \""
      T.count "/verify @\x200dsomeone" body `shouldBe` 1
      filter (T.isInfixOf "@\x200dsomeone") (T.lines body) `shouldSatisfy` all (T.isPrefixOf "- **A1**, **A2** ")
      checkPublish 12 [] body Nothing `shouldBe` []
      linkProblems (allowedLinks (review Open verdicts) confirmed) body `shouldBe` []

    it "takes one quote of each criterion in turn, and passes over a claim without a quote and one the second read dropped" $ do
      let verdicts =
            [ (verdict "A1" Met "The guide shows the command."){verdictClaims = [claimId claim, "c4", "c2", "c3"]}
            , (verdict "A2" Met "The FAQ explains the errors."){verdictClaims = ["c1", "c2"]}
            ]
          confirmed = confirming [saying "c1" "the FAQ" "It needs Java 17.", saying "c2" "the guide" "Run make demo.", saying "c3" "the log" "It ended.", claim] verdicts
      filter (T.isPrefixOf "- **") (T.lines (renderComment (review Open verdicts) confirmed))
        `shouldBe` [ "- **A1**, **A2** [the guide](<https://source.example/readme>): \"Run make demo.\""
                   , "- **A2** [the FAQ](<https://source.example/readme>): \"It needs Java 17.\""
                   , "- **A1** [the log](<https://source.example/readme>): \"It ended.\""
                   ]

    it "begins each turn with the criteria whose verdict is not Met" $ do
      let verdicts =
            [ (verdict "A1" Met "The README shows the command."){verdictClaims = ["c1", "c2"]}
            , (verdict "A2" Partly "The FAQ explains one error."){verdictClaims = ["c3", "c4"]}
            ]
          confirmed = confirming [saying ident ident "Run make demo." | ident <- ["c1", "c2", "c3", "c4"]] verdicts
      [T.take 14 line | line <- T.lines (renderComment (review Open verdicts) confirmed), "- **" `T.isPrefixOf` line]
        `shouldBe` ["- **A2** [c3](", "- **A1** [c1](", "- **A2** [c4](", "- **A1** [c2]("]

    it "cuts a quote at 400 characters" $ do
      let verdicts = [verdict "A1" Met "The README shows the command."]
          confirmed = confirming [claim{claimQuote = Just (T.replicate 401 "a")}] verdicts
      renderComment (review Open verdicts) confirmed `shouldSatisfy` T.isInfixOf (": \"" <> T.replicate 399 "a" <> "…\"")

    it "is left out when no cited claim has a quote" $ do
      let verdicts = [verdict "A1" Met "The README shows the command."]
      renderComment (review Open verdicts) (rechecked verdicts) `shouldSatisfy` (not . T.isInfixOf "What the sources say")

  describe "a run's line" $ do
    it "gives the commit once, though the record names it with the repository too, with or without a label" $ do
      let runOn repo = withRun runRecord{recordRepo = repo}
      runOn "example/repo at 0123456789abcdef0123 (Daml)" `shouldSatisfy` T.isInfixOf " on `example/repo (Daml)` at `0123456789ab`, "
      runOn "example/repo at 0123456789abcdef0123" `shouldSatisfy` T.isInfixOf " on `example/repo` at `0123456789ab`, "

    it "says after the exit that the run timed out" $
      withRun runRecord{recordExit = Just 124, recordTimedOut = True}
        `shouldSatisfy` T.isInfixOf ": exit 124, timed out, 2 passed, "

    it "ends the line of a run that did not pass with the criteria whose verdicts cite it, or says that none does, in a comment with verdicts" $ do
      let claims = claim : [claim{claimId = ident, claimInput = input} | (ident, input) <- [("c1", RunResult "a1"), ("c2", RunLines "a1" 4 6), ("c3", RunResult "a2")]]
          verdictOn ident cited = (verdict ident Partly "One test fails."){verdictClaims = cited}
          line record verdicts =
            T.concat . filter (T.isInfixOf "` Run a1, ") . T.lines $
              renderComment (review Open verdicts){reviewResult = Just result{resultRuns = [record]}} (confirming claims verdicts)
          -- what follows the link of its log
          end status = snd . T.breakOnEnd ")." . line runRecord{recordStatus = status}
      end Fail [verdictOn "A1" ["c1"]] `shouldBe` " See A1."
      end Unverified [verdictOn "A1" ["c3", "c1"], verdictOn "A2" ["c2"], verdictOn "A3" []] `shouldBe` " See A1 and A2."
      end Pass [verdictOn "A1" ["c1"]] `shouldBe` ""
      map (`end` [verdictOn "A1" ["c3", claimId claim]]) [Pass, Fail] `shouldBe` ["", " No verdict cites this run."]
      end Fail [] `shouldBe` ""
      line runRecord{recordLog = Nothing} [verdictOn "A1" []] `shouldSatisfy` T.isSuffixOf ": The tests passed."

  describe "a run's log" $ do
    let withLog = (review Open []){reviewLogs = ["a1.log"]}
        local = withLog{reviewStart = start{startRun = (startRun start){runLocal = True}}}
        body reviewed = wholeComment reviewed (rechecked [])

    it "is linked to the page of the review's own run, which the posting policy allows" $ do
      map linkUrl (links (body withLog)) `shouldBe` ["https://github.com/canton-foundation/canton-dev-fund/actions/runs/3"]
      linkProblems (allowedLinks withLog (rechecked [])) (body withLog) `shouldBe` []

    it "is in that run's artifact only when the run folder holds it" $ do
      body withLog `shouldSatisfy` T.isInfixOf "Log: `a1.log`, sha256 `0123456789ab`, in the artifact `dfreview-sandbox` of run [3]("
      body withLog{reviewLogs = []} `shouldSatisfy` T.isInfixOf "Log: `a1.log`, sha256 `0123456789ab`, not in the artifact `dfreview-sandbox` of run [3]("

    it "is linked to nothing in a local run, for which the posting policy allows no run's page" $ do
      links (body local) `shouldBe` []
      linkProblems (allowedLinks local (rechecked [])) (body withLog) `shouldSatisfy` (not . null)
      body local `shouldSatisfy` T.isInfixOf "Log: `a1.log`, sha256 `0123456789ab`.\n"

  describe "fitComment" $ do
    it "closes an open fold and code fence before the cut note, keeping the footer" $ do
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
              , "<sub>To mark a line wrong, comment `/wrong <id>` on this issue.</sub>"
              ]
          fitted = fitComment (startRun start) body
      fitted `shouldSatisfy` T.isInfixOf "</details>\n\n_Cut to fit a comment."
      fitted `shouldSatisfy` T.isInfixOf "To mark a line wrong"
      fitted `shouldSatisfy` (not . T.isInfixOf "LONG")
      T.length fitted `shouldSatisfy` (< maxChars)

    it "leaves out a heading, a severity in bold, the opening of a fold and the start of a list under which the cut left nothing" $ do
      let ending = fitComment (startRun start) . T.intercalate "\n" . ("Intro" :) . (<> ["", T.replicate 70_000 "x"])
          cutAt = ("Intro\n" <>) . (<> "\n_Cut to fit a comment.")
      ending ["", "### Runs", "", "<details><summary>What the sources say</summary>"] `shouldSatisfy` T.isPrefixOf (cutAt "")
      ending ["", "### Findings from the code checks (1)", "", "**Minor**"] `shouldSatisfy` T.isPrefixOf (cutAt "")
      ending ["", "### Criteria", "", "- One.", "", "These are not judged here:"] `shouldSatisfy` T.isPrefixOf (cutAt "\n### Criteria\n\n- One.\n")
      ending ["", "### Runs", "", "One run."] `shouldSatisfy` T.isPrefixOf (cutAt "\n### Runs\n\nOne run.\n")

    it "fits the whole comment, its marker and a long state line included, so that the writer accepts it" $ do
      let state = (emptyState 12){stateRuns = [RunEntry{entryRun = run, entryAt = at, entryBy = Just "grantee-one", entryVia = ByCommand, entryCharged = True, entryRefunded = False} | run <- [1 .. 20]]}
          passed = "- `256042` **A package link.** The package is on crates.io. MS-EVIDENCE, a tool rule"
          -- 750 lines fit without the marker and the state line; 800 do not
          body n = T.intercalate "\n" (replicate n passed <> ["", "<sub>To mark a line wrong, comment `/wrong <id>` on this issue.</sub>"])
      checkComment (fitComment (startRun start) (withState state (body 750))) `shouldBe` Right ()
      checkComment (fitComment (startRun start) (withState state (body 800))) `shouldBe` Right ()

    it "names the file that keeps a cut comment whole, and in GitHub Actions links the run whose artifacts hold it" $ do
      let outside = (startRun start){runLocal = True}
      fitComment (startRun start) longComment
        `shouldSatisfy` T.isInfixOf "_Cut to fit a comment. The full report is `full.md` in the artifact `dfreview-final` of run [3](https://github.com/canton-foundation/canton-dev-fund/actions/runs/3)._"
      fitComment outside longComment `shouldSatisfy` T.isInfixOf "_Cut to fit a comment. The full report is `full.md` in the run folder._"

  describe "fullComment" $
    it "keeps a comment whole for full.md only when fitComment cuts it" $ do
      let short = "The SDK is published."
      fullComment longComment `shouldBe` Just longComment
      fitComment (startRun start) short `shouldBe` short
      fullComment short `shouldBe` Nothing

  describe "sourceWords" $ do
    it "links a confirmed https address but shows a run's id, a Scan path and a code check's id as code" $ do
      let cited ident input summary source = claim{claimId = ident, claimInput = input, claimSummary = summary, claimSources = [source]}
          claims =
            [ claim
            , cited "def456" (RunResult "a1") "run a1, exit 0" "run a1"
            , cited "fed789" (ScanFact "/v0/dso" "/dso_party_id") "the DSO party" "Scan GET /v0/dso"
            , cited "bead01" (CodeCheck "1e4bb1") "MS-NAMES passed" "code check 1e4bb1"
            ]
          confirmed = confirming claims []
      sourceWords (numberedSources confirmed (map claimId claims))
        `shouldBe` "[README says it runs](<https://source.example/readme>); run a1, exit 0 `run a1`; the DSO party `Scan GET /v0/dso`; MS-NAMES passed `code check 1e4bb1`"
      confirmedUrls confirmed `shouldBe` ["https://source.example/readme"]

    it "gives a run's summary whole, its counts after a long command included" $ do
      let ran = claim{claimInput = RunResult "a1", claimSummary = "run a1 (cargo test --offline --workspace --all-features -- --show-output), on the review's LocalNet, exit 101, 12 passed, 3 failed, and 1 more passed but only printed that they skipped their work", claimSources = ["run a1"]}
          confirmed = confirming [ran] []
      sourceWords (numberedSources confirmed [claimId ran])
        `shouldBe` "run a1 \\(cargo test --offline --workspace --all-features -- --show-output\\), on the review's LocalNet, exit 101, 12 passed, 3 failed, and 1 more passed but only printed that they skipped their work `run a1`"

    it "leaves out the middle of words over 240 characters, so that a long command does not hide how its run ended" $ do
      let ran = claim{claimInput = RunResult "a1", claimSummary = "run a1 (" <> T.replicate 240 "x" <> "), with no network, exit 0, 3 passed", claimSources = ["run a1"]}
      sourceWords (numberedSources (confirming [ran] []) [claimId ran])
        `shouldBe` ("run a1 \\(" <> T.replicate 111 "x" <> "…" <> T.replicate 84 "x" <> "\\), with no network, exit 0, 3 passed `run a1`")

    it "shows what a code check found, and its subject, whole up to the 400 characters of a fold, and leaves out the middle of longer words" $ do
      let named size =
            let found = check Map.empty "MS-FILES" Pass "acme/sdk" (T.replicate size "x")
                cited = claim{claimInput = CodeCheck (findingId found), claimSources = ["code check c1"]}
             in sourceWords (numberedSources (confirming [cited] []){recheckedChecks = [found]} [claimId cited])
      named 389 `shouldBe` T.replicate 389 "x" <> " \\(acme/sdk\\) `code check c1`"
      named 390 `shouldBe` T.replicate 199 "x" <> "…" <> T.replicate 189 "x" <> " \\(acme/sdk\\) `code check c1`"

  describe "numberedSources" $ do
    -- the words of one claim, in a review that made these code checks
    let named made input summary =
          let cited = claim{claimInput = input, claimSummary = summary}
           in map fst (numberedSources (confirming [cited] []){recheckedChecks = made} [claimId cited])

    it "gives a file's short words whole, and leaves out of long ones the commit, then the repository, then parts of the path's middle" $ do
      let file path = named [] (TextAtRef "acme/ledger-tools" path 3 9) (T.pack path <> " lines 3 to 9 at acme/ledger-tools@0123456789ab")
      concatMap
        file
        [ "src/session.ts"
        , "packages/wallet/src/session/store.ts"
        , "packages/wallet/src/session/encrypted/local-store.ts"
        , "community/ledger/ledger-api-core/src/main/scala/com/acme/ledger/platform/config/SessionStoreConfig.scala"
        ]
        `shouldBe` [ "src/session.ts lines 3 to 9 at acme/ledger-tools@0123456789ab"
                   , "packages/wallet/src/session/store.ts lines 3 to 9 in acme/ledger-tools"
                   , "packages/wallet/src/session/encrypted/local-store.ts lines 3 to 9"
                   , "community/ledger/ledger-api-core/…/platform/config/SessionStoreConfig.scala lines 3 to 9"
                   ]

    it "names a page by its address without the scheme, as a quote from it" $
      concatMap (\input -> named [] input "the page holds the quoted words") [UrlText "https://github.com/acme/sdk/pull/7" "Merged on Monday", DeliveredPage "http://acme.example/docs" "Install the CLI"]
        `shouldBe` ["quote from github.com/acme/sdk/pull/7", "quote from acme.example/docs"]

    it "leaves out of a page's long address parts of its middle, but no pull request's number, and gives one that stays too long whole" $
      concatMap
        (\url -> named [] (UrlText url "Install the CLI") "the page holds the quoted words")
        [ "https://github.com/acme/ledger-tools/blob/0123456789abcdef0123456789abcdef01234567/docs/guide.md"
        , "https://github.com/acme-foundation-labs/ledger-reference-implementation-wallets/pull/7/files"
        , "https://docs.example/" <> T.replicate 70 "a" <> "/v1/guide.md"
        , "https://scan.example/updates/" <> T.replicate 70 "a"
        ]
        `shouldBe` [ "quote from github.com/acme/ledger-tools/…/docs/guide.md"
                   , "quote from github.com/acme-foundation-labs/…/pull/7/files"
                   , "quote from docs.example/…/v1/guide.md"
                   , "quote from scan.example/updates/" <> T.replicate 70 "a"
                   ]

    it "names a code check by what it found, then by what it looked at where that is not named yet, and one that the review does not have by the summary" $ do
      let moved = check Map.empty "MS-EVIDENCE" Unverified "https://github.com/acme/sdk/blob/main/audit.pdf" "the path is not in acme/sdk at 0123456789ab, but main had it when the report cited it."
          licensed = check Map.empty "MS-LICENSE" Pass "acme/sdk" "LICENSE is in acme/sdk at 0123456789ab, and GitHub reads it as MIT."
      concatMap (\(made, cited) -> named made (CodeCheck (findingId cited)) "MS-EVIDENCE could not be verified") [([licensed, moved], moved), ([licensed, moved], licensed), ([licensed], moved)]
        `shouldBe` [ "the path is not in acme/sdk at 0123456789ab, but main had it when the report cited it (github.com/acme/sdk/blob/main/audit.pdf)"
                   , "LICENSE is in acme/sdk at 0123456789ab, and GitHub reads it as MIT"
                   , "MS-EVIDENCE could not be verified"
                   ]

    it "names once two claims of a criterion in the same words at the same address, and both of two at different addresses" $ do
      let searched ident search = claim{claimId = ident, claimInput = NotVerifiable NotFoundAfterSearch [search], claimStanding = Unverifiable, claimSummary = "not verifiable: NOT_FOUND_AFTER_SEARCH after " <> search, claimSources = []}
          guide = claim{claimId = "abc124", claimSources = ["https://source.example/guide"]}
          claims = [searched "c0ffe1" "s1", searched "c0ffe2" "s2", claim, guide]
          confirmed = confirming claims []
      numberedSources confirmed (map claimId claims)
        `shouldBe` [("not verifiable: not found after a search", Nothing), ("README says it runs", Just "https://source.example/readme"), ("README says it runs", Just "https://source.example/guide")]
