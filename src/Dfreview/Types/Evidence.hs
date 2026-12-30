-- | The evidence check: does the delivery report hold what a reviewer needs
-- to open before the review is worth running?
module Dfreview.Types.Evidence
  ( -- * The model's map from criteria to report lines
    MapStatus (..)
  , Mapping (..)
  , DroppedAsk (..)
  , EvidenceMap (..)
  , claimsNamed

    -- * What code decides
  , ItemState (..)
  , CheckedItem (..)
  , itemReason
  , CriterionState (..)
  , needsEvidence
  , CriterionEvidence (..)
  , Completeness (..)
  , missingItems
  , alsoAskedItems
  , undecidedItems
  , noReportFound
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON, withObject, (.!=), (.:), (.:?))
import Data.Text (Text)
import Dfreview.Json (emptyWhenMissing, enumOptions, recordOptions)
import Dfreview.Types.Claim (VerifiedClaim (..))
import GHC.Generics (Generic)

-- | What the report gives for one criterion, as the model reads it. Code
-- checks each answer against the lines it cites
-- ("Dfreview.Evidence.Artifacts").
data MapStatus
  = -- | Something a reviewer can open that shows what the criterion asks.
    MapEvidence
  | -- | A sentence only, with nothing to open.
    MapStatement
  | -- | The report says the criterion was deferred, changed or not delivered.
    MapNotDelivered
  | -- | The report says the evidence went to the committee only, or offers it
    -- on request.
    MapPrivate
  | MapNone
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON MapStatus where toJSON = genericToJSON (enumOptions "Map" '_')
instance FromJSON MapStatus where parseJSON = genericParseJSON (enumOptions "Map" '_')

data Mapping = Mapping
  { mappingItem :: Text
  , mappingStatus :: MapStatus
  , mappingClaims :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Mapping where toJSON = genericToJSON (recordOptions "mapping")
instance FromJSON Mapping where parseJSON = genericParseJSON (recordOptions "mapping")

-- | An item of the checklist that the model found the report need not add,
-- why, and the claims that show it.
data DroppedAsk = DroppedAsk
  { droppedItem :: Text
  , droppedReason :: Text
  -- ^ The model's sentence, which the comment shows; empty in a map that an
  -- older build wrote.
  , droppedClaims :: [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON DroppedAsk where toJSON = genericToJSON (recordOptions "dropped")
instance FromJSON DroppedAsk where
  parseJSON = withObject "DroppedAsk" $ \o -> DroppedAsk <$> o .: "item" <*> o .:? "reason" .!= "" <*> o .: "claims"

data EvidenceMap = EvidenceMap
  { evidenceMapFinished :: Bool
  -- ^ The pass ended by its own @finish@. Only then does a criterion with
  -- no mapping count as one with no evidence.
  , evidenceMapMappings :: [Mapping]
  , evidenceMapClaims :: [VerifiedClaim]
  , evidenceMapDropped :: [DroppedAsk]
  -- ^ Each cites its own claims, so it counts also when the pass did not
  -- finish.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON EvidenceMap where toJSON = genericToJSON (recordOptions "evidenceMap")
instance FromJSON EvidenceMap where parseJSON = genericParseJSON (recordOptions "evidenceMap") . emptyWhenMissing "dropped"

-- | The state of one item of the evidence checklist.
data ItemState
  = -- | The report gives it, or the model showed that it need not.
    Present
  | Missing
  | -- | Code could not tell either way.
    NotDecided
  | -- | The item is not asked of this kind of milestone.
    NotApplicable
  | -- | The evidence is declared private, so its absence is no shortfall.
    CantVerify
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON ItemState where toJSON = genericToJSON (enumOptions "" '_')
instance FromJSON ItemState where parseJSON = genericParseJSON (enumOptions "" '_')

data CheckedItem = CheckedItem
  { checkedId :: Text
  -- ^ The checklist item: @EC-G1@, @EC-04@.
  , checkedTitle :: Text
  , checkedState :: ItemState
  , checkedBlocks :: Bool
  -- ^ A miss of this item stops the review on this milestone.
  , checkedWhy :: Maybe Text
  , checkedAsk :: Text
  -- ^ What the grantee is asked to add.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CheckedItem where toJSON = genericToJSON (recordOptions "checked")
instance FromJSON CheckedItem where parseJSON = genericParseJSON (recordOptions "checked")

-- | The most characters of why an item is missing or undecided that its line
-- in the posted comment shows: it cuts a longer reason there.
itemReason :: Int
itemReason = 400

data CriterionState
  = HasEvidence
  | NoEvidence
  | NotDelivered
  | PrivateEvidence
  | -- | The model's map is missing or unfinished.
    Undecided
  | -- | The criterion only says how the Fund decides, so nothing is
    -- delivered for it.
    Process
  | -- | The criterion only asks for the milestone's deliverables, and each
    -- of them has a state of its own.
    Restated
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON CriterionState where toJSON = genericToJSON (enumOptions "" '_')
instance FromJSON CriterionState where parseJSON = genericParseJSON (enumOptions "" '_')

-- | Whether a criterion in this state asks for evidence of its own.
needsEvidence :: CriterionState -> Bool
needsEvidence state = state /= Process && state /= Restated

data CriterionEvidence = CriterionEvidence
  { criterionEvidenceItem :: Text
  , criterionEvidenceState :: CriterionState
  , criterionEvidenceWhy :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CriterionEvidence where toJSON = genericToJSON (recordOptions "criterionEvidence")
instance FromJSON CriterionEvidence where parseJSON = genericParseJSON (recordOptions "criterionEvidence")

data Completeness = Completeness
  { completenessNoReport :: Bool
  , completenessItems :: [CheckedItem]
  , completenessCriteria :: [CriterionEvidence]
  , completenessChecklist :: Text
  -- ^ The checklist's version.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Completeness where toJSON = genericToJSON (recordOptions "completeness")
instance FromJSON Completeness where parseJSON = genericParseJSON (recordOptions "completeness")

-- | The claims with these ids that the evidence pass made, in the order of
-- the ids.
claimsNamed :: EvidenceMap -> [Text] -> [VerifiedClaim]
claimsNamed made idents = [claim | ident <- idents, claim <- evidenceMapClaims made, claimId claim == ident]

-- | The items whose absence stops an ordinary review. The evidence is
-- complete when there are none.
missingItems :: Completeness -> [CheckedItem]
missingItems c = [item | item <- completenessItems c, checkedState item == Missing, checkedBlocks item]

-- | The missing items that do not stop the review.
alsoAskedItems :: Completeness -> [CheckedItem]
alsoAskedItems c = [item | item <- completenessItems c, checkedState item == Missing, not (checkedBlocks item)]

-- | The items that would stop the review if they were missing, and that code
-- left undecided. EC-G2 is left out: it waits for the evidence map, and the
-- comment says so itself.
undecidedItems :: Completeness -> [CheckedItem]
undecidedItems c = [item | item <- completenessItems c, checkedState item == NotDecided, checkedBlocks item, checkedId item /= "EC-G2"]

-- | What the evidence check says of an issue on which the review found
-- neither a delivery report nor a comment to read in its place.
noReportFound :: Text
noReportFound = "No delivery report was found on this issue, so there is no evidence to check yet."
