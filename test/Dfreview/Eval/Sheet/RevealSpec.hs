module Dfreview.Eval.Sheet.RevealSpec (spec) where

import Data.Aeson.Text (encodeToLazyText)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Text.Lazy qualified as TL
import Data.Time (UTCTime)
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Sheet (GraderVerdict (..), step1Hash)
import Dfreview.Eval.Sheet.Publication (Publication (..))
import Dfreview.Eval.Sheet.Reveal
import Dfreview.Eval.TestSheet (fixtureRecord, record, sheet)
import Dfreview.Post.Recheck (Rechecked (..), notRefuted)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..), noSpend)
import Dfreview.Types.Check (Check (..), Severity (..), Status (..), findingId)
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), DroppedAsk (..), EvidenceMap (..), ItemState (..))
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Refutation (..), Verdict (..))
import Test.Hspec

-- | Where the grader published step 1's hash, the day before the reveals
-- below.
published :: Publication
published = Publication{publicationUrl = "https://github.com/example/repo/issues/1#issuecomment-1", publicationAt = read "2026-11-30 00:00:00 UTC"}

-- | A run whose comment shows a Met and a heads-up, each with its source,
-- and two missing evidence items, the one that does not stop the review in
-- its fold, beside two items it does not show.
shown :: EvalRecord
shown =
  record
    { recordEvidence =
        Just
          EvidenceArtifact
            { evidenceCompleteness =
                Completeness
                  { completenessNoReport = False
                  , completenessItems = [item "EC-01" Missing True, item "EC-02" Present True, item "EC-03" NotApplicable False, item "EC-04" Missing False]
                  , completenessCriteria = []
                  , completenessChecklist = "1"
                  }
            , evidenceMap = Nothing
            , evidenceModel = Nothing
            , evidenceStop = False
            , evidenceAiSkipped = Nothing
            , evidenceSpend = noSpend
            }
    , recordAssessment =
        Just
          Assessment
            { assessmentVerdicts = [botVerdict "A1" Met "The README shows the command.", botVerdict "A2" HeadsUp "The guide is two pages long."]
            , assessmentClaims =
                [ VerifiedClaim
                    { claimId = "abc123"
                    , claimInput = TextAtRef "example/repo" "README.md" 1 2
                    , claimTrust = Harness
                    , claimStanding = Observed
                    , claimSummary = "README.md says it runs"
                    , claimQuote = Nothing
                    , claimSources = ["https://example.test/readme"]
                    }
                ]
            , assessmentModel = "test-model"
            , assessmentStopped = Nothing
            }
    }
  where
    item ident state blocks =
      CheckedItem
        { checkedId = ident
        , checkedTitle = "Release link"
        , checkedState = state
        , checkedBlocks = blocks
        , checkedWhy = Just "The report does not link the release"
        , checkedAsk = "Add a link to the release."
        }

-- | The record with one evidence item alone, which code could not decide.
withUndecided :: EvalRecord -> EvalRecord
withUndecided rec = rec{recordEvidence = (\e -> e{evidenceCompleteness = (evidenceCompleteness e){completenessItems = [version]}}) <$> recordEvidence rec}
  where
    version = CheckedItem{checkedId = "EC-G1", checkedTitle = "The delivered version", checkedState = NotDecided, checkedBlocks = True, checkedWhy = Just "The report links acme/widget at what may be a branch, and a branch can change.", checkedAsk = "Name a release."}

-- | The record with one more evidence item, before the others in the
-- checklist, which the evidence check dropped for the one claim of 'shown'.
withDropped :: EvalRecord -> EvalRecord
withDropped rec = rec{recordEvidence = dropping <$> recordEvidence rec}
  where
    dropping e =
      e
        { evidenceCompleteness = (evidenceCompleteness e){completenessItems = docs : completenessItems (evidenceCompleteness e)}
        , evidenceMap = Just EvidenceMap{evidenceMapFinished = True, evidenceMapMappings = [], evidenceMapClaims = foldMap assessmentClaims (recordAssessment shown), evidenceMapDropped = [DroppedAsk{droppedItem = "EC-12", droppedReason = "The README is the docs entry point.", droppedClaims = ["abc123"]}]}
        }
    docs = CheckedItem{checkedId = "EC-12", checkedTitle = "One hosted docs entry point", checkedState = Present, checkedBlocks = False, checkedWhy = Nothing, checkedAsk = "Give one docs URL."}

-- | A code check that found the license.
licensed :: Check
licensed = Check{checkRule = "MS-LICENSE", checkStatus = Pass, checkSubject = "acme/widget", checkDetail = "LICENSE is in acme/widget at a1b2c3d4e5f6, and GitHub reads it as MIT.", checkSeverity = Info, checkUrl = Just "https://github.com/acme/widget/blob/a1b2c3d4e5f60718293a4b5c6d7e8f9012345678/LICENSE", checkLine = Nothing, checkCode = Nothing, checkAtGuess = False, checkTests = Nothing, checkPackage = Nothing}

-- | A verdict of the bot that cites the one claim of 'shown'.
botVerdict :: Text -> Verdict -> Text -> ItemVerdict
botVerdict ident kind reason =
  ItemVerdict
    { verdictItem = ident
    , verdictVerdict = kind
    , verdictReason = reason
    , verdictChecked = if kind == HeadsUp then Just "README.md at the delivered commit" else Nothing
    , verdictClaims = ["abc123"]
    , verdictRefutation = Just Confirmed
    }

-- | The time of the reveals below, with a fraction of a second.
now :: UTCTime
now = read "2026-12-01 00:00:00.75 UTC"

-- | Step 2 of 'shown', revealed from a complete step 1 at 'now'.
revealed :: Step2
revealed = either (error . T.unpack) id (revealSheet (sheet (Just GraderMet) Nothing) published shown now ["twin", "late", "twin"])

spec :: Spec
spec = describe "Dfreview.Eval.Sheet.Reveal" $ do
  describe "revealSheet" $ do
    it "refuses a step 1 that is not complete, naming what it lacks" $
      revealSheet (sheet Nothing Nothing) published record now []
        `shouldBe` Left "step 1 of 7 is not complete, so the bot's lines stay hidden:\n  A1: no verdict"

    it "refuses a step 1 of another issue than the run's" $
      revealSheet (sheet (Just GraderMet) Nothing) published record{recordIssue = 8} now []
        `shouldBe` Left "step 1 is of 7, the result is of 8"

    it "refuses a step 1 whose hash was not public before the reveal" $
      revealSheet (sheet (Just GraderMet) Nothing) published{publicationAt = now} record now []
        `shouldBe` Left "the comment https://github.com/example/repo/issues/1#issuecomment-1 was posted or last edited at 2026-12-01 00:00:00.75 UTC, not before this reveal"

    it "records step 1's hash, the reveal in whole seconds, each flag once in order, and its own hash" $ do
      (step2Sheet revealed, step2Version revealed) `shouldBe` ("reveal", 1)
      step2Step1Sha256 revealed `shouldBe` step1Hash (sheet (Just GraderMet) Nothing)
      step2RevealedAt revealed `shouldBe` "2026-12-01T00:00:00Z"
      step2Flags revealed `shouldBe` ["late", "twin"]
      step2RevealSha256 revealed `shouldBe` revealHash revealed

    it "gives the grader every line of the bot, none judged" $ do
      map judgedLineId (step2Lines revealed) `shouldBe` map botLineId (botLines shown)
      [(judgedLineJudgment l, judgedLineNote l) | l <- step2Lines revealed] `shouldBe` map (const (Nothing, "")) (botLines shown)

  describe "revealHash" $
    it "leaves out the grader's judgments and notes, and holds the flags" $ do
      let judged = revealed{step2Lines = [l{judgedLineJudgment = Just JudgmentWrong, judgedLineNote = "no"} | l <- step2Lines revealed]}
      revealHash judged `shouldBe` revealHash revealed
      revealHash revealed{step2Flags = ["late"]} `shouldNotBe` revealHash revealed

  describe "orderProblem" $
    it "accepts the step 1 a step 2 was revealed from, and refuses one changed after the reveal" $ do
      let changed = sheet (Just GraderNotMet) Nothing
      orderProblem (sheet (Just GraderMet) Nothing) revealed `shouldBe` Nothing
      orderProblem changed revealed
        `shouldBe` Just
          ( "step 1 of 7 is not the one step 2 was revealed from (sha256 "
              <> step1Hash changed
              <> ", step 2 names "
              <> step1Hash (sheet (Just GraderMet) Nothing)
              <> "): step 1 changed after the reveal"
          )

  describe "botLines" $ do
    it "shows each verdict with its reason and sources, and a heads-up with what it checked and found" $
      [botLineText l | l <- botLines shown, botLineKind l == VerdictLine]
        `shouldBe` [ "Met. The README shows the command. Sources: [README.md says it runs](<https://example.test/readme>)."
                   , "Heads-up. Checked: README.md at the delivered commit. Found: The guide is two pages long. Sources: [README.md says it runs](<https://example.test/readme>)."
                   ]

    it "names a code check that a verdict cites by what the check found" $ do
      rec <- fixtureRecord
      let onCheck a = a{assessmentVerdicts = [botVerdict "A1" Met "The license is MIT."], assessmentClaims = [c{claimInput = CodeCheck (findingId licensed)} | c <- assessmentClaims a]}
          citing = shown{recordAssessment = onCheck <$> recordAssessment shown, recordChecks = (\c -> c{checksChecks = [licensed]}) <$> recordChecks rec}
      [botLineText l | l <- botLines citing, botLineKind l == VerdictLine]
        `shouldBe` ["Met. The license is MIT. Sources: [LICENSE is in acme/widget at a1b2c3d4e5f6, and GitHub reads it as MIT](<https://example.test/readme>)."]

    it "cuts a reason and what a heads-up checked where the comment cuts them, and ends a line with no confirmed source as the comment does" $ do
      let long = T.replicate 250 "a"
          cut = T.replicate 199 "a" <> "…."
          unsourced = [(botVerdict "A1" NotMet long){verdictClaims = []}, (botVerdict "A2" HeadsUp "The guide is short."){verdictChecked = Just long, verdictClaims = []}]
          rec = shown{recordAssessment = (\a -> a{assessmentVerdicts = unsourced}) <$> recordAssessment shown}
      [botLineText l | l <- botLines rec, botLineKind l == VerdictLine]
        `shouldBe` ["Not met. " <> cut, "Heads-up. Checked: " <> cut <> " Found: The guide is short."]

    it "shows the evidence items the comment lists: those missing, and apart, after the title of their fold, those that do not stop a review" $
      [(botLineId l, botLineText l) | l <- botLines shown, botLineKind l == EvidenceLine]
        `shouldBe` [ ("evidence:EC-01", "Release link: missing. The report does not link the release. Add a link to the release.")
                   , ("evidence:EC-04", "Reviewers have also asked for these on this kind of milestone. Release link: missing; it does not stop the review. The report does not link the release. Add a link to the release.")
                   ]

    it "cuts why an evidence item is missing where the comment cuts it, in the fold too, and leaves it out where there is none" $ do
      let because why = [botLineText l | l <- botLines shown{recordEvidence = (\e -> e{evidenceCompleteness = (evidenceCompleteness e){completenessItems = [item{checkedWhy = why} | item <- completenessItems (evidenceCompleteness e)]}}) <$> recordEvidence shown}, botLineKind l == EvidenceLine]
      map (T.isInfixOf (T.replicate 399 "a" <> "….")) (because (Just (T.replicate 401 "a"))) `shouldBe` [True, True]
      because Nothing `shouldBe` ["Release link: missing. Add a link to the release.", "Reviewers have also asked for these on this kind of milestone. Release link: missing; it does not stop the review. Add a link to the release."]

    it "shows under EC-G2 each criterion with no evidence, and an item asked only for criteria whose evidence went to the committee as Can't verify" $ do
      rec <- fixtureRecord
      let checked ident state = CheckedItem{checkedId = ident, checkedTitle = "Evidence", checkedState = state, checkedBlocks = True, checkedWhy = Just "None is given", checkedAsk = "Give it."}
          none = CriterionEvidence{criterionEvidenceItem = "A1", criterionEvidenceState = NoEvidence, criterionEvidenceWhy = Just "the report gives only a statement for it"}
          gaps = rec{recordEvidence = (\e -> e{evidenceCompleteness = (evidenceCompleteness e){completenessItems = [checked "EC-G2" Missing, checked "EC-08" CantVerify], completenessCriteria = [none]}}) <$> recordEvidence rec}
      [(botLineId l, botLineText l) | l <- botLines gaps, botLineKind l == EvidenceLine]
        `shouldBe` [ ("evidence:EC-G2", "Evidence: missing. None is given. Give it.")
                   , ("evidence:EC-G2|A1", "A1, \"The tool runs.\": the report gives only a statement for it.")
                   , ("evidence:EC-08", "Evidence: can't verify. None is given.")
                   ]

    it "shows an item that code could not decide after the title of its fold, with what is unclear and what to add" $ do
      rec <- fixtureRecord
      [(botLineId l, botLineText l) | l <- botLines (withUndecided rec), botLineKind l == EvidenceLine]
        `shouldBe` [("evidence:EC-G1", "The evidence check did not decide these. The delivered version: not decided. The report links acme/widget at what may be a branch, and a branch can change. Name a release.")]

    it "shows an item that the evidence check dropped after those that code could not decide, with the title of its fold, why the report need not add it and the sources cited for that" $
      drop 1 [(botLineId l, botLineText l) | l <- botLines (withDropped (withUndecided shown)), botLineKind l == EvidenceLine]
        `shouldBe` [("evidence:EC-12", "The evidence check found that the report need not add these. One hosted docs entry point: need not be added. The README is the docs entry point. Sources: [README.md says it runs](<https://example.test/readme>).")]

    it "shows an item's title and words, and a criterion's words, escaped as the comment shows them" $ do
      rec <- fixtureRecord
      let item = CheckedItem{checkedId = "EC-G2", checkedTitle = "Evidence *each*", checkedState = Missing, checkedBlocks = True, checkedWhy = Just "It names a_b <here>.", checkedAsk = "Give it."}
          none = CriterionEvidence{criterionEvidenceItem = "A1", criterionEvidenceState = NoEvidence, criterionEvidenceWhy = Just "only <b>"}
          marked = rec{recordEvidence = (\e -> e{evidenceCompleteness = (evidenceCompleteness e){completenessItems = [item], completenessCriteria = [none]}}) <$> recordEvidence rec}
      [botLineText l | l <- botLines marked, botLineKind l == EvidenceLine]
        `shouldBe` ["Evidence \\*each\\*: missing. It names a\\_b &lt;here&gt;. Give it.", "A1, \"The tool runs.\": only &lt;b&gt;."]

    it "shows no evidence item where no report was found, as the comment lists none" $ do
      let noReport = shown{recordEvidence = (\e -> e{evidenceCompleteness = (evidenceCompleteness e){completenessNoReport = True}}) <$> recordEvidence shown}
      [botLineId l | l <- botLines noReport, botLineKind l == EvidenceLine] `shouldBe` []

    it "shows a gate and a check in the words of the comment's line after its id, escaped as the comment shows them, and a check after the headings it stands under" $ do
      rec <- fixtureRecord
      let vote = GateResult{gateId = "open-vote", gateTitle = "Vote", gateLevel = GatePass, gateSummary = "The vote passed (60.00% in favor).", gateLinks = [GateLink{gateLinkUrl = "https://example.test/vote", gateLinkLabel = "vote result"}]}
          check status subject = Check{checkRule = "MS-REF", checkStatus = status, checkSubject = subject, checkDetail = "tag v1 is at a_b", checkSeverity = Minor, checkUrl = Nothing, checkLine = Nothing, checkCode = Nothing, checkAtGuess = False, checkTests = Nothing, checkPackage = Nothing}
          gated = rec{recordChecks = (\c -> c{checksGates = [vote], checksChecks = [check Fail "acme/tool", check Unverified "acme/app", check Pass "acme/lib"]}) <$> recordChecks rec}
      [botLineText l | l <- botLines gated, botLineKind l `elem` [GateLine, CheckLine]]
        `shouldBe` [ "**Vote**: Pass. The vote passed \\(60.00% in favor\\). Sources: [vote result](<https://example.test/vote>)."
                   , "Findings from the code checks, Minor. tag v1 is at a\\_b. MS-REF, a tool rule"
                   , "Checks that neither passed nor failed. **acme/app.** tag v1 is at a\\_b. MS-REF, a tool rule"
                   , "Passed checks. **acme/lib.** tag v1 is at a\\_b. MS-REF, a tool rule"
                   ]

    it "shows no check whose words a missing evidence item gives, as the comment has no line for it" $ do
      rec <- fixtureRecord
      let asked = licensed{checkRule = "MS-FILES", checkStatus = Unverified, checkDetail = "The report does not link the release"}
          twice = shown{recordChecks = (\c -> c{checksChecks = [asked, licensed]}) <$> recordChecks rec}
      [botLineId l | l <- botLines twice, botLineKind l == CheckLine] `shouldBe` ["check:" <> findingId licensed]

    it "writes for the tests' data the line of each kind that eval/GRADER.md shows" $ do
      page <- TIO.readFile "eval/GRADER.md"
      rec <- fixtureRecord
      let gate = GateResult{gateId = "G1", gateTitle = "Gate one", gateLevel = GatePass, gateSummary = "The committee accepted the proposal.", gateLinks = []}
          gated = shown{recordChecks = (\c -> c{checksGates = [gate], checksChecks = [licensed]}) <$> recordChecks rec}
          -- the verdict, the heads-up and the first evidence item of 'shown',
          -- an item that code could not decide, one that the evidence check
          -- dropped, a gate and a code check; of a Can't verify the page gives
          -- only a reason
          written = take 3 (botLines shown) <> filter ((/= VerdictLine) . botLineKind) (botLines (withDropped (withUndecided gated)))
          onPage field value = ("\"" <> field <> "\": " <> TL.toStrict (encodeToLazyText value)) `T.isInfixOf` page
      [l | l <- written, not (onPage "text" (botLineText l))] `shouldBe` []
      (("`" <> notRefuted <> "`") `T.isInfixOf` page) `shouldBe` True
      -- the page gives the heads-up without its id
      [botLineId l | l <- written, not (onPage "id" (botLineId l))] `shouldBe` ["verdict:A2"]

    it "shows nothing of a run that left no checks, no evidence check and no verdicts" $
      botLines record `shouldBe` []

  describe "the lines of each kind" $ do
    let missingG2 =
          EvidenceArtifact
            { evidenceCompleteness =
                Completeness
                  { completenessNoReport = False
                  , completenessItems = [CheckedItem{checkedId = "EC-G2", checkedTitle = "Evidence", checkedState = Missing, checkedBlocks = True, checkedWhy = Nothing, checkedAsk = "Give it."}]
                  , completenessCriteria = [CriterionEvidence{criterionEvidenceItem = "A1", criterionEvidenceState = NoEvidence, criterionEvidenceWhy = Nothing}]
                  , completenessChecklist = "1"
                  }
            , evidenceMap = Nothing
            , evidenceModel = Nothing
            , evidenceStop = False
            , evidenceAiSkipped = Nothing
            , evidenceSpend = noSpend
            }
        nothingPosted = Rechecked{recheckedVerdicts = [], recheckedClaims = mempty, recheckedDropped = [], recheckedChecks = []}
    it "gives no verdict line when nothing was posted" $
      verdictLines nothingPosted `shouldBe` []

    it "gives no evidence line without an evidence check, and no criterion under EC-G2 without the checks" $ do
      evidenceLines nothingPosted Nothing Nothing `shouldBe` []
      map botLineId (evidenceLines nothingPosted Nothing (Just missingG2)) `shouldBe` ["evidence:EC-G2"]

    it "gives a gate its id as item, and a check none" $ do
      let gate = GateResult{gateId = "G1", gateTitle = "Gate one", gateLevel = GatePass, gateSummary = "Done.", gateLinks = []}
          check = Check{checkRule = "MS-REF", checkStatus = Pass, checkSubject = "acme/tool", checkDetail = "ok", checkSeverity = Minor, checkUrl = Nothing, checkLine = Nothing, checkCode = Nothing, checkAtGuess = False, checkTests = Nothing, checkPackage = Nothing}
      [(botLineId l, botLineKind l, botLineItem l) | l <- gateLines [gate]] `shouldBe` [("gate:G1", GateLine, Just "G1")]
      [(botLineId l, botLineKind l, botLineItem l) | l <- checkLines [check]] `shouldBe` [("check:" <> findingId check, CheckLine, Nothing)]
