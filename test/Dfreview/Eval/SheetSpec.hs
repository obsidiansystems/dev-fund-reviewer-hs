module Dfreview.Eval.SheetSpec (spec) where

import Data.Aeson.Text (encodeToLazyText)
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Text.Lazy qualified as TL
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Outcome (Outcome (..))
import Dfreview.Eval.Run (EvalRecord (..), readRecord)
import Dfreview.Eval.Score (CriterionScore (..), MilestoneScore (..), scoreMilestone)
import Dfreview.Eval.Sheet
import Dfreview.Eval.Sheet.Publication
import Dfreview.Eval.Sheet.Reveal
import Dfreview.GitHub (Comment (..))
import Dfreview.Post.Recheck (notRefuted)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..), noSpend)
import Dfreview.Types.Check (Check (..), Severity (..), Status (..))
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), DroppedAsk (..), EvidenceMap (..), ItemState (..))
import Dfreview.Types.Gate (GateLink (..), GateResult (..), Level (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Refutation (..), Verdict (..))
import Test.Hspec

criterion :: Maybe GraderVerdict -> SheetCriterion
criterion verdict =
  SheetCriterion
    { sheetCriterionId = "A1"
    , sheetCriterionKind = "deliverable"
    , sheetCriterionText = "a doc"
    , sheetCriterionLine = Just 1
    , sheetCriterionVerdict = verdict
    , sheetCriterionCheckable = Just True
    , sheetCriterionWhy = Nothing
    , sheetCriterionQualityCall = Just False
    , sheetCriterionNote = ""
    }

sheet :: Maybe GraderVerdict -> Maybe [Problem] -> Step1
sheet verdict problems =
  Step1
    { step1Sheet = "blind"
    , step1Version = 1
    , step1Issue = 7
    , step1Title = "Test milestone 1"
    , step1Url = "https://example.test/issues/7"
    , step1Cutoff = Just "2026-06-30T13:03:42Z"
    , step1Stratum = Just Accepted
    , step1CriteriaSource = "the approved proposal"
    , step1Delivery = []
    , step1Links = []
    , step1Criteria = [criterion verdict]
    , step1Problems = problems
    , step1Flags = []
    , step1Grader = ""
    , step1RecordedAt = ""
    , step1Salt = "00"
    }

record :: EvalRecord
record =
  EvalRecord
    { recordIssue = 7
    , recordCutoff = Just "2026-06-30T13:03:42Z"
    , recordStarter = Nothing
    , recordTeamStaff = False
    , recordChecks = Nothing
    , recordEvidence = Nothing
    , recordAssessment = Nothing
    , recordError = Nothing
    }

-- | The record of the run folder in the fixtures.
fixtureRecord :: IO EvalRecord
fixtureRecord = readRecord "test/fixtures/eval-run" >>= either (fail . T.unpack) pure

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
        , evidenceMap = Just EvidenceMap{evidenceMapFinished = True, evidenceMapMappings = [], evidenceMapClaims = foldMap assessmentClaims (recordAssessment shown), evidenceMapDropped = [DroppedAsk{droppedItem = "EC-12", droppedClaims = ["abc123"]}]}
        }
    docs = CheckedItem{checkedId = "EC-12", checkedTitle = "One hosted docs entry point", checkedState = Present, checkedBlocks = False, checkedWhy = Nothing, checkedAsk = "Give one docs URL."}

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

spec :: Spec
spec = describe "Dfreview.Eval.Sheet" $ do
  describe "step1Gaps" $ do
    it "accepts a filled-in criterion" $
      step1Gaps (sheet (Just GraderMet) Nothing) `shouldBe` []

    it "asks for a verdict and for the problems of a sent-back milestone" $ do
      step1Gaps (sheet Nothing Nothing) `shouldSatisfy` \gaps -> case gaps of
        (_ : _) -> "A1: no verdict" `elem` gaps
        [] -> False
      step1Gaps ((sheet (Just GraderMet) (Just [])){step1Stratum = Just SentBack})
        `shouldSatisfy` \gaps -> "problems: none. A sent-back milestone has at least one problem a reviewer raised" `elem` gaps

  describe "blindSheet" $
    it "lists the criteria the run read, so that each pairs with the run's verdict on it" $ do
      rec <- fixtureRecord
      input <- either (fail . T.unpack) pure (blindInputOf rec)
      let blank = blindSheet "00" input (Just Accepted) []
      [(criterionScoreId c, criterionScoreBot c) | c <- milestoneScoreCriteria (scoreMilestone blank rec)] `shouldBe` [("A1", OutcomeCannotVerify)]

  describe "revealSheet" $ do
    it "refuses a step 1 that is not complete" $ do
      let now = read "2026-12-01 00:00:00 UTC"
      case revealSheet (sheet Nothing Nothing) published record now [] of
        Left why -> why `shouldSatisfy` \t -> "is not complete" `T.isInfixOf` t
        Right _ -> expectationFailure "expected the reveal to be refused"

    it "records step 1's hash" $ do
      let now = read "2026-12-01 00:00:00 UTC"
          step1 = sheet (Just GraderMet) Nothing
      case revealSheet step1 published record now [] of
        Left why -> expectationFailure (show why)
        Right step2 -> step2Step1Sha256 step2 `shouldBe` step1Hash step1

    it "refuses a step 1 whose hash was not public before the reveal" $ do
      let now = read "2026-12-01 00:00:00 UTC"
      revealSheet (sheet (Just GraderMet) Nothing) published{publicationAt = now} record now [] `shouldSatisfy` isLeft

  describe "publicationOf" $ do
    let step1 = sheet (Just GraderMet) Nothing
        url = "https://github.com/example/repo/issues/1#issuecomment-1"
        comment =
          Comment
            { commentId = 1
            , commentAuthor = "grader"
            , commentBody = "Step 1 of issue 7: " <> step1Hash step1
            , commentCreatedAt = read "2026-11-30 00:00:00 UTC"
            , commentUpdatedAt = read "2026-11-30 01:00:00 UTC"
            , commentUrl = url
            , commentNodeId = ""
            }
    it "takes the comment's last edit as the time the hash was public" $
      publicationOf step1 url comment `shouldBe` Right Publication{publicationUrl = url, publicationAt = read "2026-11-30 01:00:00 UTC"}

    it "refuses a comment without step 1's hash, or at another address" $ do
      publicationOf step1 url comment{commentBody = "Step 1 of issue 7 is done."} `shouldSatisfy` isLeft
      publicationOf step1 url comment{commentUrl = "https://github.com/example/repo/issues/2#issuecomment-1"} `shouldSatisfy` isLeft

  describe "commentPath" $
    it "reads the API path of a comment's address on an issue or a pull request" $ do
      commentPath "https://github.com/example/repo/pull/3#issuecomment-42" `shouldBe` Just "repos/example/repo/issues/comments/42"
      commentPath "https://github.com/example/repo/issues/3" `shouldBe` Nothing

  describe "botLines" $ do
    it "shows each verdict with its reason and sources, and a heads-up with what it checked and found" $
      [botLineText l | l <- botLines shown, botLineKind l == VerdictLine]
        `shouldBe` [ "Met. The README shows the command. Sources: [README.md says it runs](<https://example.test/readme>)."
                   , "Heads-up. Checked: README.md at the delivered commit. Found: The guide is two pages long. Sources: [README.md says it runs](<https://example.test/readme>)."
                   ]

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

    it "shows an item that the evidence check dropped after those that code could not decide, with the title of its fold and the sources cited for it" $
      drop 1 [(botLineId l, botLineText l) | l <- botLines (withDropped (withUndecided shown)), botLineKind l == EvidenceLine]
        `shouldBe` [("evidence:EC-12", "The evidence check found that the report need not add these. One hosted docs entry point: need not be added. Sources: [README.md says it runs](<https://example.test/readme>).")]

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

    it "writes for the tests' data the line of each kind that eval/GRADER.md shows" $ do
      page <- TIO.readFile "eval/GRADER.md"
      rec <- fixtureRecord
      let gate = GateResult{gateId = "G1", gateTitle = "Gate one", gateLevel = GatePass, gateSummary = "The committee accepted the proposal.", gateLinks = []}
          passed = Check{checkRule = "MS-LICENSE", checkStatus = Pass, checkSubject = "acme/widget", checkDetail = "LICENSE is in acme/widget at a1b2c3d4e5f6, and GitHub reads it as MIT.", checkSeverity = Info, checkUrl = Just "https://github.com/acme/widget/blob/a1b2c3d4e5f60718293a4b5c6d7e8f9012345678/LICENSE", checkLine = Nothing, checkCode = Nothing, checkAtGuess = False, checkTests = Nothing, checkPackage = Nothing}
          gated = shown{recordChecks = (\c -> c{checksGates = [gate], checksChecks = [passed]}) <$> recordChecks rec}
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

  describe "orderProblem" $ do
    it "refuses a step 1 changed after the reveal" $ do
      let now = read "2026-12-01 00:00:00 UTC"
          step1 = sheet (Just GraderMet) Nothing
      case revealSheet step1 published record now [] of
        Left why -> expectationFailure (show why)
        Right step2 -> do
          orderProblem step1 step2 `shouldBe` Nothing
          orderProblem (sheet (Just GraderNotMet) Nothing) step2 `shouldSatisfy` \case
            Just _ -> True
            Nothing -> False
