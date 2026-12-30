-- | The evidence decision: the no-report case, the criteria's evidence
-- states from the map, the checklist items from their signals — the cases
-- that decide whether the review stops — and the asks that the model looks
-- at once more.
module Dfreview.Evidence.DecideSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config.Rules (check)
import Dfreview.Evidence.Checklist (Checklist (..), ChecklistItem (..), loadChecklist)
import Dfreview.Evidence.Decide (Ask (..), asksOf, decide, stopsReview)
import Dfreview.Evidence.Signals (factsOf)
import Dfreview.Job.Checks (atGuess)
import Dfreview.StandIn (pullAddress)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim (..))
import Dfreview.Types.Evidence
  ( CheckedItem (..)
  , Completeness (..)
  , CriterionEvidence (..)
  , CriterionState (..)
  , DroppedAsk (..)
  , EvidenceMap (..)
  , ItemState (..)
  , MapStatus (..)
  , Mapping (..)
  , missingItems
  )
import Dfreview.Types.Milestone
  ( Context (..)
  , Criterion (..)
  , CriterionKind (..)
  , IssueRef (..)
  , IssueState (..)
  , ReportComment (..)
  , SpecSource (..)
  , Target (..)
  )
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.Run (Mode (..), RunInfo (..), Trigger (..))
import Test.Hspec hiding (context)

-- | A criterion, with its id, kind and text.
criterion :: Text -> CriterionKind -> Text -> Criterion
criterion ident kind text = Criterion{criterionId = ident, criterionKind = kind, criterionText = text, criterionRaw = Nothing, criterionLine = 1}

-- | Two criteria: D1 delivers code, A1 asks for reproducible steps.
theCriteria :: [Criterion]
theCriteria =
  [ criterion "D1" Deliverable "Deliver an SDK, a library of Daml code, with tests."
  , criterion "A1" Acceptance "The system processes transactions correctly."
  ]

-- | A spec read from the proposal.
theSpec :: M.Spec
theSpec =
  M.Spec
    { specSource = FromProposal
    , specMilestone = Just "1"
    , specCriteria = theCriteria
    , specNotJudged = []
    , specProposal = Nothing
    , specChampionLines = []
    , specOrganization = Nothing
    , specNotes = []
    }

-- | The delivery report's text: a link, a path and a package version for
-- D1, and a plain sentence for A1.
theBody :: Text
theBody =
  T.unlines
    [ "Delivery of milestone 1."
    , "The SDK is released at https://github.com/acme/sdk/releases/tag/v1.0.0"
    , "Read the guide at `docs/guide.md`; the crate `acme-core@1.2.3` is on crates.io."
    , "The quick start was followed, and it worked."
    ]

-- | A context whose report says what the lines above say.
theContext :: Context
theContext =
  Context
    { contextIssue = anIssue
    , contextSpec = theSpec
    , contextDelivery = [aComment]
    , contextLater = []
    , contextEarlier = []
    , contextOthers = []
    , contextTargets = [aTarget]
    }

-- | The context of a milestone with this one criterion.
askingFor :: Text -> Context
askingFor text = theContext{contextSpec = theSpec{M.specCriteria = [criterion "A1" Acceptance text]}}

anIssue :: IssueRef
anIssue =
  IssueRef
    { issueRefNumber = 42
    , issueRefTitle = "Milestone 1"
    , issueRefUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/42"
    , issueRefState = Open
    , issueRefBody = ""
    }

aComment :: ReportComment
aComment =
  ReportComment
    { reportId = 0
    , reportAuthor = "acme-dev"
    , reportCreatedAt = read "2026-01-10 10:00:00 UTC"
    , reportEditedAt = Nothing
    , reportUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/42"
    , reportBody = theBody
    }

-- | The delivered repository, at a commit the report names by a link.
aTarget :: Target
aTarget =
  Target
    { targetRepo = "acme/sdk"
    , targetSha = "abc1234def5678"
    , targetHow = "release v1.0.0 linked in the report"
    , targetGuessed = False
    , targetBeforeReport = True
    , targetAlsoNamed = []
    }

-- | A guessed target: the report names no version.
aGuessedTarget :: Target
aGuessedTarget =
  Target
    { targetRepo = "acme/sdk"
    , targetSha = "abc1234def5678"
    , targetHow = "the branch head at the report"
    , targetGuessed = True
    , targetBeforeReport = False
    , targetAlsoNamed = []
    }

-- | A claim code accepted, citing the report's lines.
aClaim :: Text -> ClaimInput -> VerifiedClaim
aClaim ident input =
  VerifiedClaim
    { claimId = ident
    , claimInput = input
    , claimTrust = minBound
    , claimStanding = minBound
    , claimSummary = ""
    , claimQuote = Nothing
    , claimSources = []
    }

-- | A finished map: D1's evidence is the report's lines with a link, and
-- A1's is a statement only.
aFinishedMap :: EvidenceMap
aFinishedMap =
  EvidenceMap
    { evidenceMapFinished = True
    , evidenceMapMappings =
        [ Mapping{mappingItem = "D1", mappingStatus = MapEvidence, mappingClaims = ["d1e001"]}
        , Mapping{mappingItem = "A1", mappingStatus = MapStatement, mappingClaims = ["a1s001"]}
        ]
    , evidenceMapClaims =
        [aClaim "d1e001" (ReportText 0 2 2), aClaim "a1s001" (ReportText 0 4 4)]
    , evidenceMapDropped = []
    }

-- | An unfinished map.
anUnfinishedMap :: EvidenceMap
anUnfinishedMap = aFinishedMap{evidenceMapFinished = False}

-- | The decision on a report that says only this, where the map cites
-- these claims for D1 and nothing for A1. The checks found the fix, its
-- release and @docs/guide.md@ gone, and the other fix in a repository that
-- may be private.
decideCiting :: Checklist -> [ClaimInput] -> Text -> Completeness
decideCiting list cited body =
  decide list theContext{contextDelivery = [aComment{reportBody = body}]} [gone theFix, gone theRelease, noGuide, notShown] (Just mapped)
  where
    gone url = (check mempty "MS-EVIDENCE" Fail url "The delivery report cites it, but GitHub does not have it."){checkCode = Just Absent}
    notShown = (check mempty "MS-EVIDENCE" Unverified theOtherFix "GitHub does not show this repository; it may be private."){checkCode = Just MaybePrivate}
    claims = zipWith aClaim ["d1e001", "d1e002"] cited
    mapped =
      aFinishedMap
        { evidenceMapMappings =
            [ Mapping{mappingItem = "D1", mappingStatus = MapEvidence, mappingClaims = map claimId claims}
            , Mapping{mappingItem = "A1", mappingStatus = MapNone, mappingClaims = []}
            ]
        , evidenceMapClaims = claims
        }

-- | The check that found @docs/guide.md@ gone.
noGuide :: Check
noGuide = (check mempty "MS-FILES" Fail "1 path" "The delivery report names docs/guide.md, which is not in acme/sdk at abc1234def56."){checkCode = Just Absent}

-- | The links that the reports for 'decideCiting' give.
theFix, theRelease, theOtherFix :: Text
theFix = "https://github.com/acme/sdk/commit/abc1234"
theRelease = "https://github.com/acme/sdk/releases/tag/v1.0.0"
theOtherFix = "https://github.com/acme/internal/commit/abc1234"

-- | The first line of the report.
firstLine :: ClaimInput
firstLine = ReportText 0 1 1

-- | What a decision says of a criterion's evidence, and why.
evidenceFor :: Text -> Completeness -> [(CriterionState, Maybe Text)]
evidenceFor ident complete =
  [(criterionEvidenceState found, criterionEvidenceWhy found) | found <- completenessCriteria complete, criterionEvidenceItem found == ident]

-- | What 'decideCiting' says of D1's evidence, and why.
evidenceOfD1 :: Checklist -> [ClaimInput] -> Text -> [(CriterionState, Maybe Text)]
evidenceOfD1 list cited body = evidenceFor "D1" (decideCiting list cited body)

-- | The shipped checklist, loaded once.
theChecklist :: IO Checklist
theChecklist = do
  loaded <- loadChecklist "criteria/evidence-checklist.json"
  either (fail . T.unpack) pure loaded

-- | The state an id was decided in.
stateOfId :: Checklist -> Text -> IO ItemState
stateOfId list ident = do
  let complete = decide list theContext [] (Just aFinishedMap)
  case [item | item <- completenessItems complete, checkedId item == ident] of
    (item : _) -> pure (checkedState item)
    [] -> expectationFailure ("no item " <> T.unpack ident) >> pure NotApplicable

-- | A run in a mode, forced by a listed reviewer or not.
runOf :: Mode -> Bool -> RunInfo
runOf mode force =
  RunInfo
    { runId = 1
    , runAttempt = 1
    , runAt = read "2026-01-11 10:00:00 UTC"
    , runTrigger = ByDaily
    , runMode = mode
    , runStarter = Nothing
    , runTeamStaff = Just False
    , runForce = force
    , runCharged = False
    , runCommentId = Nothing
    , runLocal = False
    }

-- | Whether the evidence check stops an ordinary review, a forced one, a
-- measurement and a forced measurement.
stopsFor :: Completeness -> [Bool]
stopsFor complete = [stopsReview (runOf mode force) complete | (mode, force) <- [(Review, False), (Review, True), (Measure, False), (Measure, True)]]

spec :: Spec
spec = describe "Dfreview.Evidence.Decide" $ do
  it "decides no report: EC-G2 is missing, and nothing else is asked" $ do
    list <- theChecklist
    let complete = decide list theContext{contextDelivery = [], contextLater = []} [] Nothing
    completenessNoReport complete `shouldBe` True
    map checkedId (missingItems complete) `shouldBe` ["EC-G2"]
    case completenessItems complete of
      (item : _) -> checkedWhy item `shouldBe` Just "No delivery report was found on this issue, so there is no evidence to check yet."
      [] -> expectationFailure "no item at all"

  it "decides no report with a checklist that lacks EC-G2: the item has a title and an ask of its own" $ do
    list <- theChecklist
    let without = list{checklistItems = [item | item <- checklistItems list, itemId item /= "EC-G2"]}
        complete = decide without theContext{contextDelivery = [], contextLater = []} [] Nothing
    [(checkedId item, checkedTitle item, checkedAsk item) | item <- completenessItems complete]
      `shouldBe` [("EC-G2", "Evidence for each acceptance criterion", "Post a delivery report on this issue.")]

  it "decides a finished map where one criterion has only a statement: EC-G2 is missing" $ do
    list <- theChecklist
    let complete = decide list theContext [] (Just aFinishedMap)
    case [item | item <- completenessItems complete, checkedId item == "EC-G2"] of
      (item : _) -> do
        checkedState item `shouldBe` Missing
        checkedBlocks item `shouldBe` True
      [] -> expectationFailure "no EC-G2"

  it "decides that a criterion has no evidence when every link and path it cites is gone, and names the first and counts the rest" $ do
    list <- theChecklist
    let allGone why = [(NoEvidence, Just ("the only evidence given does not exist: " <> why))]
    evidenceOfD1 list [firstLine] "The guide is in `docs/guide.md`." `shouldBe` allGone "docs/guide.md is not in the delivered commit"
    evidenceOfD1 list [firstLine, firstLine] ("The fix is in " <> theFix) `shouldBe` allGone (theFix <> " does not open")
    evidenceOfD1 list [firstLine] ("The fix is in " <> theFix <> ", released as " <> theRelease) `shouldBe` allGone (theFix <> " does not open and 1 more is gone")
    evidenceOfD1 list [firstLine] ("The fix is in " <> theFix <> ", released as " <> theRelease <> ", and the guide in `docs/guide.md`.") `shouldBe` allGone (theFix <> " does not open and 2 more are gone")

  it "keeps the evidence of a criterion that cites, beside a link that is gone, a quote on a page, a code check, a path no check found gone or a link that may be private" $ do
    list <- theChecklist
    evidenceOfD1 list [firstLine, UrlText "https://acme.example/guide" "Run the tests."] ("The fix is in " <> theFix) `shouldBe` [(HasEvidence, Nothing)]
    evidenceOfD1 list [firstLine, CodeCheck "abc123"] ("The fix is in " <> theFix) `shouldBe` [(HasEvidence, Nothing)]
    evidenceOfD1 list [firstLine] ("The fix is in " <> theFix <> ", and the client in `src/client.rs`.") `shouldBe` [(HasEvidence, Nothing)]
    evidenceOfD1 list [firstLine] ("The fixes are in " <> theFix <> " and " <> theOtherFix) `shouldBe` [(HasEvidence, Nothing)]

  it "blocks on EC-03 where a file the delivered commit lacks was a criterion's only evidence, and not for a criterion the map cites nothing for" $ do
    list <- theChecklist
    let missingFiles cited body = [(checkedState item, checkedBlocks item) | item <- completenessItems (decideCiting list cited body), checkedId item == "EC-03"]
    missingFiles [firstLine] "The guide is in `docs/guide.md`." `shouldBe` [(Missing, True)]
    missingFiles [firstLine] "The guide is in `docs/guide.md`. <!-- https://acme.example/guide -->" `shouldBe` [(Missing, True)]
    missingFiles [firstLine] "The guide is in `docs/guide.md` and at https://acme.example/guide" `shouldBe` [(Missing, False)]
    missingFiles [firstLine, ReportText 0 2 2] ("The guide is in `docs/guide.md`.\nThe fix is in " <> theFix) `shouldBe` [(Missing, False)]

  it "asks for a file that a guessed commit lacks without blocking on EC-03, though it was a criterion's only evidence" $ do
    list <- theChecklist
    let guessed = theContext{contextDelivery = [aComment{reportBody = "The guide is in `docs/guide.md`."}], contextTargets = [aGuessedTarget]}
        complete = decide list guessed [atGuess [aGuessedTarget] noGuide] (Just aFinishedMap{evidenceMapClaims = [aClaim "d1e001" firstLine]})
    [(checkedState item, checkedBlocks item) | item <- completenessItems complete, checkedId item == "EC-03"] `shouldBe` [(Missing, False)]

  it "decides a criterion by the evidence map, each time with the reason: undecided when the map was not made or did not finish, and else as the map says" $ do
    list <- theChecklist
    let decidedBy = evidenceFor "D1" . decide list theContext []
        mapped status = Just aFinishedMap{evidenceMapMappings = [Mapping{mappingItem = "D1", mappingStatus = status, mappingClaims = []}]}
    decidedBy Nothing `shouldBe` [(Undecided, Just "the evidence map was not made in this run")]
    decidedBy (Just anUnfinishedMap) `shouldBe` [(Undecided, Just "the evidence map did not finish")]
    decidedBy (Just aFinishedMap{evidenceMapMappings = []}) `shouldBe` [(NoEvidence, Just "no evidence for it was found in the report")]
    decidedBy (mapped MapNone) `shouldBe` [(NoEvidence, Just "the report gives no link, file, package version, pull request or test log that shows it")]
    decidedBy (mapped MapStatement) `shouldBe` [(NoEvidence, Just "the report gives only a statement for it, with nothing a reviewer can open")]
    decidedBy (mapped MapNotDelivered) `shouldBe` [(NotDelivered, Just "the report says it was deferred, changed or not delivered")]
    decidedBy (mapped MapPrivate) `shouldBe` [(PrivateEvidence, Just "the report says its evidence went to the committee only, is private or is offered on request")]

  it "decides a criterion that only says how the Fund decides, which the map leaves out: nothing blocks" $ do
    list <- theChecklist
    let accepts = criterion "A1" Acceptance "The committee accepts the milestone."
        context = theContext{contextSpec = theSpec{M.specCriteria = take 1 theCriteria <> [accepts]}}
        mapped = aFinishedMap{evidenceMapMappings = [Mapping{mappingItem = "D1", mappingStatus = MapEvidence, mappingClaims = ["d1e001"]}]}
    missingItems (decide list context [] (Just mapped)) `shouldBe` []

  it "decides a criterion that only asks for the deliverables: beside them it needs no evidence, and alone it does" $ do
    list <- theChecklist
    let completed = criterion "A1" Acceptance "Deliverables completed as specified for each milestone"
        decided criteria = decide list theContext{contextSpec = theSpec{M.specCriteria = criteria}} [] (Just aFinishedMap)
        states criteria = [criterionEvidenceState evidence | evidence <- completenessCriteria (decided criteria)]
        beside = take 1 theCriteria <> [completed]
    states beside `shouldBe` [HasEvidence, Restated]
    missingItems (decided beside) `shouldBe` []
    states [completed] `shouldBe` [NoEvidence]

  it "decides node steps asked only for a criterion whose evidence went to the committee: EC-08 is CantVerify and nothing blocks" $ do
    list <- theChecklist
    let onTestNet = criterion "A1" Acceptance "The demo runs on TestNet."
        context =
          theContext
            { contextSpec = theSpec{M.specCriteria = [onTestNet]}
            , contextDelivery = [aComment{reportBody = "The TestNet run and its logs went to the committee only."}]
            }
        private = EvidenceMap{evidenceMapFinished = True, evidenceMapMappings = [Mapping{mappingItem = "A1", mappingStatus = MapPrivate, mappingClaims = []}], evidenceMapClaims = [], evidenceMapDropped = []}
        complete = decide list context [] (Just private)
    [checkedState item | item <- completenessItems complete, checkedId item == "EC-08"] `shouldBe` [CantVerify]
    missingItems complete `shouldBe` []

  it "decides node steps asked for a criterion whose evidence went to the committee and for one that says how the Fund decides: EC-08 is CantVerify" $ do
    list <- theChecklist
    let onTestNet = criterion "A1" Acceptance "The demo runs on TestNet."
        accepts = criterion "A2" Acceptance "The committee accepts the milestone on LocalNet."
        context =
          theContext
            { contextSpec = theSpec{M.specCriteria = [onTestNet, accepts]}
            , contextDelivery = [aComment{reportBody = "The TestNet run and its logs went to the committee only."}]
            }
        private = EvidenceMap{evidenceMapFinished = True, evidenceMapMappings = [Mapping{mappingItem = "A1", mappingStatus = MapPrivate, mappingClaims = []}], evidenceMapClaims = [], evidenceMapDropped = []}
    [checkedState item | item <- completenessItems (decide list context [] (Just private)), checkedId item == "EC-08"] `shouldBe` [CantVerify]

  it "decides a guessed target when every criterion's evidence went to the committee: EC-G1, asked of every milestone, still blocks" $ do
    list <- theChecklist
    let private = EvidenceMap{evidenceMapFinished = True, evidenceMapMappings = [Mapping{mappingItem = ident, mappingStatus = MapPrivate, mappingClaims = []} | ident <- ["D1", "A1"]], evidenceMapClaims = [], evidenceMapDropped = []}
        complete = decide list theContext{contextTargets = [aGuessedTarget]} [] (Just private)
    [(checkedState item, checkedBlocks item) | item <- completenessItems complete, checkedId item == "EC-G1"] `shouldBe` [(Missing, True)]

  it "counts in EC-G2's reason no criterion that only says how the Fund decides, only asks for the deliverables or repeats the words of another" $ do
    list <- theChecklist
    let accepts = criterion "A2" Acceptance "The committee accepts the milestone."
        aligned = criterion "A3" Acceptance "Alignment with stated value metrics."
        repeated = criterion "A4" Acceptance "The system processes transactions correctly."
        context = theContext{contextSpec = theSpec{M.specCriteria = theCriteria <> [accepts, aligned, repeated]}}
    [checkedWhy item | item <- completenessItems (decide list context [] (Just aFinishedMap)), checkedId item == "EC-G2"]
      `shouldBe` [Just "No evidence is given for 1 of 2 criteria."]

  it "decides an unfinished map: EC-G2 is NotDecided and nothing blocks" $ do
    list <- theChecklist
    let complete = decide list theContext [] (Just anUnfinishedMap)
    case [item | item <- completenessItems complete, checkedId item == "EC-G2"] of
      (item : _) -> checkedState item `shouldBe` NotDecided
      [] -> expectationFailure "no EC-G2"
    missingItems complete `shouldBe` []

  it "decides a guessed target: EC-G1 is missing" $ do
    list <- theChecklist
    let guessed = theContext{contextTargets = [aGuessedTarget]}
        complete = decide list guessed [] Nothing
    case [item | item <- completenessItems complete, checkedId item == "EC-G1"] of
      (item : _) -> do
        checkedState item `shouldBe` Missing
        checkedBlocks item `shouldBe` True
      [] -> expectationFailure "no EC-G1"

  it "gives what is unclear as the reason of an item that it cannot decide, and no reason where the item's signal gives none" $ do
    list <- theChecklist
    let atBranch = theContext{contextDelivery = [aComment{reportBody = "The SDK is at https://github.com/acme/sdk/tree/main."}], contextTargets = [aGuessedTarget]}
    [(checkedState item, checkedBlocks item, checkedWhy item) | item <- completenessItems (decide list atBranch [] Nothing), checkedId item `elem` ["EC-G1", "EC-07"]]
      `shouldBe` [(NotDecided, True, Just "The report links acme/sdk at what may be a branch, and a branch can change."), (NotDecided, False, Nothing)]

  it "asks no more for what the model dropped, also when its map did not finish, but still stops for a missing item that blocks" $ do
    list <- theChecklist
    let guessed = theContext{contextTargets = [aGuessedTarget]}
        droppingFrom made items = decide list guessed [] (Just made{evidenceMapDropped = [DroppedAsk{droppedItem = item, droppedReason = "", droppedClaims = ["d1e001"]} | item <- items]})
        dropping = droppingFrom aFinishedMap
        asked = map (itemId . askItem) . asksOf list (factsOf guessed [])
        stopping = map checkedId . missingItems
    asked (dropping []) `shouldBe` ["EC-01", "EC-02", "EC-06"]
    asked (dropping ["EC-02"]) `shouldBe` ["EC-01", "EC-06"]
    asked (droppingFrom anUnfinishedMap ["EC-02"]) `shouldBe` ["EC-01", "EC-06"]
    stopping (dropping ["EC-G1"]) `shouldBe` stopping (dropping [])
    [(checkedState item, checkedWhy item) | item <- completenessItems (dropping ["EC-02"]), checkedId item == "EC-02"] `shouldBe` [(Present, Nothing)]

  it "asks the model about every missing item that does not block, but for the three that a code check settles, the one on the docs once a check of the variables failed, and the one on the amendment once a check looked one up" $ do
    list <- theChecklist
    let missed item = CheckedItem{checkedId = itemId item, checkedTitle = itemTitle item, checkedState = Missing, checkedBlocks = False, checkedWhy = Nothing, checkedAsk = itemAsk item}
        everyMiss = Completeness{completenessNoReport = False, completenessItems = map missed (checklistItems list), completenessCriteria = [], completenessChecklist = checklistVersion list}
        shown checks = map (itemId . askItem) (asksOf list (factsOf theContext checks) everyMiss)
        settled checks = [itemId item | item <- checklistItems list, itemId item `notElem` shown checks]
        names status = check mempty "MS-NAMES" status "acme/sdk" "The README tells users to set PARTY."
    map settled [[], [names Pass], [names Unverified]] `shouldBe` replicate 3 ["EC-G3", "EC-03", "EC-04"]
    settled [names Pass, names Fail] `shouldBe` ["EC-G3", "EC-03", "EC-04", "EC-07"]
    settled [check mempty "MS-EVIDENCE" Unverified (pullAddress 31) "not merged yet"] `shouldBe` ["EC-G3", "EC-G4", "EC-03", "EC-04"]

  it "decides an item whose kind does not apply as NotApplicable" $ do
    list <- theChecklist
    -- EC-12 asks for a docs entry, and this milestone delivers no docs.
    stateOfId list "EC-12" >>= (`shouldBe` NotApplicable)

  it "asks how security was reviewed where a criterion names a review of the team's own, though the milestone is neither code nor an audit, and not for another claim on security" $ do
    list <- theChecklist
    let statesOf text = [checkedState item | item <- completenessItems (decide list (asking text) [] Nothing), checkedId item == "EC-14"]
        asking text =
          theContext
            { contextSpec = theSpec{M.specCriteria = [criterion "A1" Acceptance text, criterion "A2" Acceptance "The payment flow works"]}
            , contextDelivery = [aComment{reportBody = "The payment flow is done."}]
            }
    map statesOf ["Internal audit of the payment flow", "Internal security review of the payment flow", "The payment flow is secure"] `shouldBe` [[Missing], [Missing], [NotApplicable]]

  it "asks in the checklist's words, but for update IDs or the deployment alone where the steps that need a node are on a network that others can reach" $ do
    list <- theChecklist
    let asksOn network = [(checkedId item, checkedAsk item) | item <- completenessItems (decide list (askingFor ("The transfer runs on " <> network)) [] Nothing)]
        inItsWords = [(itemId item, itemAsk item) | item <- checklistItems list]
    asksOn "LocalNet" `shouldBe` inItsWords
    filter (`notElem` inItsWords) (asksOn "TestNet")
      `shouldBe` [("EC-08", "Give the update IDs of the transactions on DevNet, TestNet or MainNet that do what the criteria say, or link the deployment there.")]

  it "decides EC-19, evidence that went to the committee, as present when the report declares some and as not applicable when it declares none, and blocks nothing for it" $ do
    list <- theChecklist
    let decided context = [(checkedState item, checkedBlocks item) | item <- completenessItems (decide list context [] (Just aFinishedMap)), checkedId item == "EC-19"]
    decided theContext `shouldBe` [(NotApplicable, False)]
    decided theContext{contextDelivery = [aComment{reportBody = "The TestNet run and its logs went to the committee only."}]} `shouldBe` [(Present, False)]

  it "decides an item that is present: EC-G3, whose links all open" $ do
    list <- theChecklist
    let complete = decide list theContext [] (Just aFinishedMap)
    case [item | item <- completenessItems complete, checkedId item == "EC-G3"] of
      (item : _) -> checkedState item `shouldBe` Present
      [] -> expectationFailure "no EC-G3"

  it "stops an ordinary review that misses a blocking item, and no forced run or measurement" $ do
    list <- theChecklist
    stopsFor (decide list theContext{contextTargets = [aGuessedTarget]} [] Nothing) `shouldBe` [True, False, False, False]

  it "stops an ordinary review of an issue with no report, and no forced run or measurement" $ do
    list <- theChecklist
    stopsFor (decide list theContext{contextDelivery = [], contextLater = []} [] Nothing) `shouldBe` [True, False, False, False]

  it "stops no run when no blocking item is missing" $ do
    list <- theChecklist
    stopsFor (decide list theContext [] (Just anUnfinishedMap)) `shouldBe` [False, False, False, False]
