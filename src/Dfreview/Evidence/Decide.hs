-- | The evidence check: does the delivery report give, for each criterion,
-- something a reviewer can open, and what reviewers usually ask for on
-- this kind of milestone?
--
-- The model's evidence map says what the report gives for each criterion.
-- Each item of the checklist is then answered by its signals
-- ("Dfreview.Evidence.Signals"). A missing item whose condition says it
-- blocks stops the review until the report changes or a listed reviewer
-- reruns it. One that does not block is an ask to the team, which the
-- model may drop.
module Dfreview.Evidence.Decide
  ( -- * The checklist
    Checklist (..)
  , ChecklistItem (..)
  , loadChecklist

    -- * The decision
  , decide
  , decideWith
  , Ask (..)
  , asksOf
  , stopsReview
  ) where

import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Dfreview.Evidence.Artifacts (checksAmendment, citedClaims, deadEvidence)
import Dfreview.Evidence.Checklist
  ( Checklist (..)
  , ChecklistItem (..)
  , loadChecklist
  , scopeHolds
  )
import Dfreview.Evidence.Checklist.Words (Condition (..), Signal (..))
import Dfreview.Evidence.Kinds (milestoneKinds, namesOwnReview)
import Dfreview.Evidence.Signals (Answer (..), Facts (..), condition, factsOf, signal)
import Dfreview.Evidence.Signals.Conditions (onlyOnSharedNetworks)
import Dfreview.Evidence.Signals.Facts (allText, checksOf, claimsOf, criteriaOf, criteriaTexts, failureAmong, mappingsOf)
import Dfreview.Spec.Process (isProcess, restatesDeliverables)
import Dfreview.Text (isAre, showText, upTo)
import Dfreview.Types.Check (Check)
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
  , alsoAskedItems
  , missingItems
  , needsEvidence
  , noReportFound
  )
import Dfreview.Types.Milestone (Context (..), Criterion (..), Spec (..), contextRepos)
import Dfreview.Types.Run (Mode (..), RunInfo (..))

-- | The decision, from the context, the code checks and the model's map.
-- The READMEs of the delivered repositories are not passed through here:
-- a job that has them calls 'decideWith'.
decide :: Checklist -> Context -> [Check] -> Maybe EvidenceMap -> Completeness
decide checklist context checks maybeMap =
  decideWith checklist (factsOf context checks){factsMap = maybeMap}

-- | The decision, with the READMEs and the map already in the facts. This
-- is what the evidence job calls.
decideWith :: Checklist -> Facts -> Completeness
decideWith checklist facts
  | null (contextDelivery context) = missingReport checklist
  | otherwise =
      Completeness
        { completenessNoReport = False
        , completenessItems = map (checkedItem decided) (checklistItems checklist)
        , completenessCriteria = criteria
        , completenessChecklist = checklistVersion checklist
        }
  where
    context = factsContext facts
    kinds = milestoneKinds (criteriaTexts facts) (allText facts) (contextRepos context)
    criteria = criterionStates facts
    decided = facts{factsKinds = kinds, factsCriteria = criteria}

-- | What a review asks the team to add though it does not stop for it: the
-- checklist's item, and why code found it missing.
data Ask = Ask
  { askItem :: ChecklistItem
  , askWhy :: Maybe Text
  }
  deriving stock (Eq, Show)

-- | The asks of a decision on these facts, for the model to look at once
-- more. One that a code check settled is not among them.
asksOf :: Checklist -> Facts -> Completeness -> [Ask]
asksOf checklist facts complete =
  [ Ask{askItem = item, askWhy = checkedWhy asked}
  | asked <- alsoAskedItems complete
  , item <- checklistItems checklist
  , itemId item == checkedId asked
  , not (any (`elem` settledByChecks facts) (itemPresentIf item))
  ]

-- | What the code checks settle: whether the links open, whether the files
-- and packages that the report names exist, whether an amendment that it
-- links was merged, and that the documents and the code do not agree on
-- environment variables. The model has no say in these. A README's sentence
-- on work still to come settles nothing, since code cannot tell whose work
-- it is about.
settledByChecks :: Facts -> [Signal]
settledByChecks facts =
  [SignalLinksOpen, SignalNamedFiles, SignalPackagePublished]
    <> [SignalAmendment | any checksAmendment (factsChecks facts)]
    <> [SignalDocsMatch | isJust (failureAmong (checksOf facts "MS-NAMES"))]

-- | Whether the review stops at the evidence check: an item that blocks
-- is missing, and the run is a review that was not forced. A forced run
-- and a measurement go on, with a report or without one.
stopsReview :: RunInfo -> Completeness -> Bool
stopsReview run complete = not (null (missingItems complete)) && runMode run == Review && not (runForce run)

-- | With no delivery comment there is no evidence to check yet. One item
-- is missing: the checklist's EC-G2, evidence for each criterion.
missingReport :: Checklist -> Completeness
missingReport checklist =
  Completeness
    { completenessNoReport = True
    , completenessItems =
        [ CheckedItem
            { checkedId = "EC-G2"
            , checkedTitle = maybe "Evidence for each acceptance criterion" itemTitle g2
            , checkedState = Missing
            , checkedBlocks = True
            , checkedWhy = Just noReportFound
            , checkedAsk = maybe "Post a delivery report on this issue." itemAsk g2
            }
        ]
    , completenessCriteria = []
    , completenessChecklist = checklistVersion checklist
    }
  where
    g2 = find ((== "EC-G2") . itemId) (checklistItems checklist)

-- | The evidence state of each criterion, from the model's map. A
-- criterion that only says how the Fund decides needs no evidence,
-- whatever the map says, nor does one that only asks for the deliverables
-- when the milestone lists them; without a finished map every other
-- criterion is undecided. A criterion has no evidence when the code checks
-- show that all it cites is gone, and its reason names the first link or
-- path that is gone and counts the rest.
criterionStates :: Facts -> [CriterionEvidence]
criterionStates facts = map stateOf criteria
  where
    criteria = criteriaOf facts
    mappings = mappingsOf facts
    claims = claimsOf facts
    stateOf criterion =
      CriterionEvidence{criterionEvidenceItem = criterionId criterion, criterionEvidenceState = found, criterionEvidenceWhy = why}
      where
        (found, why) = judged criterion
    -- the state of one criterion, and why
    judged criterion
      | isProcess (criterionText criterion) = (Process, Just "it says how the Fund decides, not what is delivered")
      | restatesDeliverables criteria criterion =
          (Restated, Just "it only asks for the deliverables, and each of them is checked on its own")
      | otherwise = case factsMap facts of
          Nothing -> (Undecided, Just "the evidence map was not made in this run")
          Just evidenceMap
            | not (evidenceMapFinished evidenceMap) -> (Undecided, Just "the evidence map did not finish")
            | otherwise -> decided criterion
    decided criterion = case mappingStatus <$> mapping of
      Nothing -> (NoEvidence, Just "no evidence for it was found in the report")
      Just MapNone -> (NoEvidence, Just "the report gives no link, file, package version, pull request or test log that shows it")
      Just MapStatement -> (NoEvidence, Just "the report gives only a statement for it, with nothing a reviewer can open")
      Just MapNotDelivered -> (NotDelivered, Just "the report says it was deferred, changed or not delivered")
      Just MapPrivate -> (PrivateEvidence, Just "the report says its evidence went to the committee only, is private or is offered on request")
      Just MapEvidence
        | null gone -> (HasEvidence, Nothing)
        | otherwise -> (NoEvidence, Just ("the only evidence given does not exist: " <> upTo 1 moreGone gone))
      where
        mapping = Map.lookup (criterionId criterion) mappings
        gone = foldMap (deadEvidence (factsContext facts) (factsChecks facts) . citedClaims claims) mapping
    -- the rest by their count only, since the criterion's line in the
    -- comment holds 200 characters of the reason
    moreGone n = showText n <> " more " <> isAre n <> " gone"

-- | One checklist item, decided. An item that does not apply to the
-- milestone's kinds, or whose trigger does not hold, is not applicable; the
-- one on security claims applies to every kind where a criterion names a
-- review of the team's own. Otherwise the first signal that finds the item
-- present decides; failing that, the first that finds it missing; failing
-- that, code cannot tell, and the first that says what is unclear gives the
-- reason. Only a missing or undecided item can block the review. A missing
-- item that would block only for criteria whose evidence went to the
-- committee or is offered on request is Can't verify, and blocks nothing.
-- The item that asks the report to declare such evidence is never missing:
-- with none declared, it does not apply. Nor is one that blocks nothing and
-- that the model's pass dropped.
checkedItem :: Facts -> ChecklistItem -> CheckedItem
checkedItem facts item
  | not applies = result NotApplicable Nothing False
  | (_ : _) <- [found | Yes found <- answers] = result Present Nothing False
  | itemBlocks item == CondCantVerify = result NotApplicable Nothing False
  | not blocks && itemId item `elem` dropped = result Present Nothing False
  | why : _ <- [why | No why <- answers] = missing why
  | otherwise = result NotDecided (listToMaybe [why | Unclear why <- answers]) blocks
  where
    applies = maybe ofItsKinds triggered (itemTrigger item)
    triggered trigger =
      condition trigger facts
        && (ofItsKinds || (trigger == CondSecurityClaims && any namesOwnReview (criteriaTexts facts)))
    ofItsKinds = any (scopeHolds (factsKinds facts)) (itemAppliesTo item)
    answers = map (`signal` facts) (itemPresentIf item)
    blocks = condition (itemBlocks item) facts
    dropped = map droppedItem (foldMap evidenceMapDropped (factsMap facts))
    missing why
      | blocks && not (null blockingStates) && all (== PrivateEvidence) blockingStates = result CantVerify (Just why) False
      | otherwise = result Missing (Just why) blocks
    -- The states of the criteria whose own words make the item block, less
    -- those that need no evidence. An item that blocks on every milestone
    -- blocks for no criterion in particular.
    blockingStates =
      [ criterionEvidenceState evidence
      | itemBlocks item /= CondAlways
      , criterion <- criteriaOf facts
      , condition (itemBlocks item) (alone criterion)
      , evidence <- factsCriteria facts
      , criterionEvidenceItem evidence == criterionId criterion
      , needsEvidence (criterionEvidenceState evidence)
      ]
    -- the milestone as if the criterion were its only one
    alone criterion = facts{factsContext = context{contextSpec = (contextSpec context){specCriteria = [criterion]}}}
    context = factsContext facts
    result itemState why blocking =
      CheckedItem
        { checkedId = itemId item
        , checkedTitle = itemTitle item
        , checkedState = itemState
        , checkedBlocks = blocking
        , checkedWhy = why
        , checkedAsk = askOf facts item
        }

-- | What the grantee is asked to add: the checklist's words, but where the
-- criteria put the steps that need a node only on networks that others can
-- reach, only what a reviewer can look up there.
askOf :: Facts -> ChecklistItem -> Text
askOf facts item
  | SignalNodeSteps `elem` itemPresentIf item && onlyOnSharedNetworks facts =
      "Give the update IDs of the transactions on DevNet, TestNet or MainNet that do what the criteria say, or link the deployment there."
  | otherwise = itemAsk item
