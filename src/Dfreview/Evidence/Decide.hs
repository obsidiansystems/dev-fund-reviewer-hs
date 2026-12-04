-- | The evidence check: does the delivery report give, for each criterion,
-- something a reviewer can open? The checklist's items are asked in file
-- order, each answered by its signals; the model's map says what the
-- report gives for each criterion, and code checks that answer. An item
-- that is missing, and whose miss stops the review, keeps the review from
-- going on until the report changes or a listed reviewer forces it.
module Dfreview.Evidence.Decide
  ( -- * The checklist
    Checklist (..)
  , ChecklistItem (..)
  , loadChecklist
    -- * The decision
  , decide
  , decideWith
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Report (ownText)
import Dfreview.Evidence.Checklist
  ( Checklist (..)
  , ChecklistItem (..)
  , loadChecklist
  , scopeHolds
  )
import Dfreview.Evidence.Kinds (milestoneKinds)
import Dfreview.Evidence.Signals (Answer (..), Facts (..), condition, factsOf, signal)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Evidence
  ( CheckedItem (..)
  , Completeness (..)
  , CriterionEvidence (..)
  , CriterionState (..)
  , EvidenceMap (..)
  , ItemState (..)
  , MapStatus (..)
  , Mapping (..)
  )
import Dfreview.Types.Milestone (Context (..), Criterion (..), ReportComment (..), Spec (..), Target (..))

-- | The decision, from the context, the code checks and the model's map.
-- The READMEs of the delivered repositories are not passed through here:
-- a job that has them calls 'decideWith'.
decide :: Checklist -> Context -> [Check] -> Maybe EvidenceMap -> Completeness
decide checklist context checks maybeMap =
  decideWith checklist (factsOf context checks) {factsMap = maybeMap}

-- | The decision, with the READMEs of the delivered repositories and the
-- map read into the facts. This is what the evidence job calls.
decideWith :: Checklist -> Facts -> Completeness
decideWith checklist facts
  | null delivery = noReport
  | otherwise = fromReport
  where
    context = factsContext facts
    delivery = contextDelivery context
    noReport = missingReport (itemG2 checklist)
    fromReport = reportDecided checklist facts

-- | The checklist's EC-G2, which a report without evidence stops on.
itemG2 :: Checklist -> Maybe ChecklistItem
itemG2 checklist = find ((== "EC-G2") . itemId) (checklistItems checklist)

-- | No delivery comment: there is no evidence to check yet, and one item
-- is missing.
missingReport :: Maybe ChecklistItem -> Completeness
missingReport g2 =
  Completeness
    { completenessNoReport = True
    , completenessItems =
        [ CheckedItem
            { checkedId = "EC-G2"
            , checkedTitle = maybe "Evidence for each acceptance criterion" itemTitle g2
            , checkedState = Missing
            , checkedBlocks = True
            , checkedWhy = Just why
            , checkedAsk = maybe "Post a delivery report on this issue." itemAsk g2
            }
        ]
    , completenessCriteria = []
    , completenessChecklist = ""
    , completenessNotes = []
    }
  where
    why = "No delivery report was found on this issue, so there is no evidence to check yet."

-- | The decision on a report.
reportDecided :: Checklist -> Facts -> Completeness
reportDecided checklist facts = Completeness
  { completenessNoReport = False
  , completenessItems = checked
  , completenessCriteria = criteria
  , completenessChecklist = checklistVersion checklist
  , completenessNotes = notes
  }
  where
    kinds =
      milestoneKinds
        (criteriaList facts)
        (allText facts)
        (map targetRepo (contextTargets (factsContext facts)))
    factsWithKinds = facts {factsKinds = kinds}
    criteria = criterionStates checklist factsWithKinds
    factsDecided = factsWithKinds {factsCriteria = criteria}
    checked = map (checkedItem factsDecided) (checklistItems checklist)
    notes = map note (checklistItems checklist)

-- | The note for one item: what it asks, when it is missing.
note :: ChecklistItem -> Text
note item = itemAsk item

-- | The report's text and the later comments', which the signals read
-- together.
allText :: Facts -> Text
allText facts =
  T.intercalate
    "\n"
    ( map
        (ownText . reportBody)
        (contextDelivery (factsContext facts) <> contextLater (factsContext facts))
    )

-- | The criteria's own words.
criteriaList :: Facts -> [Text]
criteriaList facts = map criterionText (specCriteria (contextSpec (factsContext facts)))

-- | The evidence states the model's map gives the criteria, or why they
-- are undecided.
criterionStates :: Checklist -> Facts -> [CriterionEvidence]
criterionStates _checklist facts = case factsMap facts of
  Nothing -> undecided "the evidence map was not made in this run"
  Just evidenceMap
    | not (evidenceMapFinished evidenceMap) -> undecided "the evidence map did not finish"
    | otherwise -> map decided (criteriaOf facts)
  where
    criteriaOf = specCriteria . contextSpec . factsContext
    undecided why =
      [ CriterionEvidence
          { criterionEvidenceItem = criterionId criterion
          , criterionEvidenceState = Undecided
          , criterionEvidenceWhy = Just why
          }
      | criterion <- criteriaOf facts
      ]
    decided criterion = case Map.lookup (criterionId criterion) (mappingsOf facts) of
      Nothing -> CriterionEvidence (criterionId criterion) NoEvidence (Just "no evidence for it was found in the report")
      Just mapping -> fromMapping criterion mapping
    fromMapping criterion mapping = case mappingStatus mapping of
      MapNone -> CriterionEvidence (criterionId criterion) NoEvidence (Just noneWhy)
      MapStatement -> CriterionEvidence (criterionId criterion) NoEvidence (Just statementWhy)
      MapNotDelivered -> CriterionEvidence (criterionId criterion) NotDelivered (Just "the report says it was deferred, changed or not delivered")
      MapPrivate -> CriterionEvidence (criterionId criterion) PrivateEvidence (Just "the report says its evidence went to the committee only or is private")
      MapEvidence -> CriterionEvidence (criterionId criterion) HasEvidence Nothing
    noneWhy = "the report gives no link, file, package version, pull request or test log that shows it"
    statementWhy = "the report gives only a statement for it, with nothing a reviewer can open"

-- | The map's mappings, by the criterion they answer.
mappingsOf :: Facts -> Map Text Mapping
mappingsOf facts = case factsMap facts of
  Nothing -> Map.empty
  Just evidenceMap' -> Map.fromList [(mappingItem mapping, mapping) | mapping <- evidenceMapMappings evidenceMap']

-- | One checklist item, decided.
checkedItem :: Facts -> ChecklistItem -> CheckedItem
checkedItem facts item
  | not (appliesTo kinds (itemAppliesTo item)) || not (triggered item) = notApplicable
  | otherwise = fromSignals
  where
    kinds = factsKinds facts
    appliesTo kinds' = any (scopeHolds kinds')
    triggered item' = case itemTrigger item' of
      Nothing -> True
      Just cond -> condition cond facts
    notApplicable =
      CheckedItem
        { checkedId = itemId item
        , checkedTitle = itemTitle item
        , checkedState = NotApplicable
        , checkedBlocks = False
        , checkedWhy = Nothing
        , checkedAsk = itemAsk item
        }
    answers = map (`signal` facts) (itemPresentIf item)
    fromSignals = case [found | Yes found <- answers] of
      (found : _) -> present found
      [] -> case [why | No why <- answers] of
        (why : _) -> missingItem why
        [] -> notDecided
    present _found =
      CheckedItem
        { checkedId = itemId item
        , checkedTitle = itemTitle item
        , checkedState = Present
        , checkedBlocks = condition (itemBlocks item) facts
        , checkedWhy = Nothing
        , checkedAsk = itemAsk item
        }
    notDecided =
      CheckedItem
        { checkedId = itemId item
        , checkedTitle = itemTitle item
        , checkedState = NotDecided
        , checkedBlocks = condition (itemBlocks item) facts
        , checkedWhy = Nothing
        , checkedAsk = itemAsk item
        }
    missingItem why =
      CheckedItem
        { checkedId = itemId item
        , checkedTitle = itemTitle item
        , checkedState = Missing
        , checkedBlocks = condition (itemBlocks item) facts
        , checkedWhy = Just why
        , checkedAsk = itemAsk item
        }
