-- | @criteria/evidence-checklist.json@: the questions reviewers ask of a
-- delivery report, by the kind of milestone the criteria say it delivers.
-- The file is the policy; this module reads it and nothing else may write
-- it. Every name of a signal, a condition and a kind of milestone must be
-- one the code knows: a name the file spells wrong stops the load, so the
-- policy cannot go silent by a typo.
module Dfreview.Evidence.Checklist
  ( -- * What the milestone delivers
    Kind (..)
  , kindsOf
  , kindWord
  , Scope (..)
  , scopeHolds

    -- * The names the items use
  , Signal (..)
  , Condition (..)

    -- * The file
  , Checklist (..)
  , ChecklistItem (..)
  , loadChecklist
  ) where

import Control.Exception (IOException, try)
import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', genericToJSON, withObject, withText, (.:), (.:?))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List (find)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (enumOptions, recordOptions)
import GHC.Generics (Generic)
import System.Directory (doesFileExist)

-- | What the milestone is to deliver. One criterion can say several, and
-- the checklist asks only the items whose @applies_to@ names one of them.
data Kind
  = Code
  | Deployed
  | Docs
  | Integration
  | Audit
  | Usage
  | Node
  | Maintenance
  | Performance
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Kind where toJSON = genericToJSON (enumOptions "" '_')

instance FromJSON Kind where
  parseJSON = withText "Kind" $ \name -> either (fail . T.unpack) pure (kindOfName name)

-- | The names the file and the posted comment use.
kindName :: Kind -> Text
kindName = \case
  Code -> "code"
  Deployed -> "deployed"
  Docs -> "docs"
  Integration -> "integration"
  Audit -> "audit"
  Usage -> "usage"
  Node -> "node"
  Maintenance -> "maintenance"
  Performance -> "performance"

-- | A kind as the file names it, or why it is not one. An unknown name
-- stops the load.
kindOfName :: Text -> Either Text Kind
kindOfName name = case find ((== T.toLower name) . kindName) [minBound .. maxBound] of
  Just kind -> Right kind
  Nothing -> Left ("unknown milestone kind " <> name)

-- | The kinds an item's @applies_to@ names.
kindsOf :: [Kind] -> Set Kind
kindsOf = Set.fromList

-- | The kind in words, for a note that names what a milestone delivers.
kindWord :: Kind -> Text
kindWord = kindName

-- | What the delivery report must give, or what is missing.
data Signal
  = SignalNamedVersion
  | SignalEvidenceMap
  | SignalLinksOpen
  | SignalAmendment
  | SignalTestSteps
  | SignalVersionsStated
  | SignalNamedFiles
  | SignalPackagePublished
  | SignalSampleOutput
  | SignalTestsExplained
  | SignalDocsMatch
  | SignalNodeSteps
  | SignalDeploymentUrl
  | SignalWalletShown
  | SignalRecording
  | SignalDocsEntry
  | SignalUpstreamPrs
  | SignalSecurityReview
  | SignalAuditReport
  | SignalAdopters
  | SignalUsageSources
  | SignalPartClaimed
  | SignalPrivateDeclared
  | SignalMaintenanceLines
  | SignalPerformanceRun
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Signal where toJSON = genericToJSON (enumOptions "Signal" '_')
instance FromJSON Signal where
  parseJSON = withText "Signal" $ \name -> either (fail . T.unpack) pure (signalOfName name)

signalName :: Signal -> Text
signalName = \case
  SignalNamedVersion -> "named_version"
  SignalEvidenceMap -> "evidence_map"
  SignalLinksOpen -> "links_open"
  SignalAmendment -> "amendment"
  SignalTestSteps -> "test_steps"
  SignalVersionsStated -> "versions_stated"
  SignalNamedFiles -> "named_files"
  SignalPackagePublished -> "package_published"
  SignalSampleOutput -> "sample_output"
  SignalTestsExplained -> "tests_explained"
  SignalDocsMatch -> "docs_match"
  SignalNodeSteps -> "node_steps"
  SignalDeploymentUrl -> "deployment_url"
  SignalWalletShown -> "wallet_shown"
  SignalRecording -> "recording"
  SignalDocsEntry -> "docs_entry"
  SignalUpstreamPrs -> "upstream_prs"
  SignalSecurityReview -> "security_review"
  SignalAuditReport -> "audit_report"
  SignalAdopters -> "adopters"
  SignalUsageSources -> "usage_sources"
  SignalPartClaimed -> "part_claimed"
  SignalPrivateDeclared -> "private_declared"
  SignalMaintenanceLines -> "maintenance_lines"
  SignalPerformanceRun -> "performance_run"

signalOfName :: Text -> Either Text Signal
signalOfName name = case find ((== T.toLower name) . signalName) [minBound .. maxBound] of
  Just signal -> Right signal
  Nothing -> Left ("unknown signal " <> name)

-- | Whether an item is asked of this milestone, and whether a miss stops
-- the review.
data Condition
  = CondAlways
  | CondNever
  | CondCantVerify
  | CondVersionedDelivery
  | CondCriteriaSayReproducible
  | CondOnlyEvidence
  | CondPublishesPackage
  | CondCriteriaPromiseVersion
  | CondCriteriaNameOutputs
  | CondCriteriaNameNetwork
  | CondCriteriaSayLive
  | CondCriteriaNameWallet
  | CondCriteriaNamePrs
  | CondSecurityClaims
  | CondAuditMilestone
  | CondCriteriaCountAdopters
  | CondTieredPayment
  | CondChangeWords
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Condition where toJSON = genericToJSON (enumOptions "Cond" '_')
instance FromJSON Condition where
  parseJSON = withText "Condition" $ \name -> either (fail . T.unpack) pure (conditionOfName name)

conditionName :: Condition -> Text
conditionName = \case
  CondAlways -> "always"
  CondNever -> "never"
  CondCantVerify -> "cant_verify"
  CondVersionedDelivery -> "versioned_delivery"
  CondCriteriaSayReproducible -> "criteria_say_reproducible"
  CondOnlyEvidence -> "only_evidence"
  CondPublishesPackage -> "publishes_package"
  CondCriteriaPromiseVersion -> "criteria_promise_version"
  CondCriteriaNameOutputs -> "criteria_name_outputs"
  CondCriteriaNameNetwork -> "criteria_name_network"
  CondCriteriaSayLive -> "criteria_say_live"
  CondCriteriaNameWallet -> "criteria_name_wallet"
  CondCriteriaNamePrs -> "criteria_name_prs"
  CondSecurityClaims -> "security_claims"
  CondAuditMilestone -> "audit_milestone"
  CondCriteriaCountAdopters -> "criteria_count_adopters"
  CondTieredPayment -> "tiered_payment"
  CondChangeWords -> "change_words"

conditionOfName :: Text -> Either Text Condition
conditionOfName name = case find ((== T.toLower name) . conditionName) [minBound .. maxBound] of
  Just condition -> Right condition
  Nothing -> Left ("unknown condition " <> name)

-- | The kinds an item's @applies_to@ names: @all@ names every kind, the
-- other names name one.
data Scope
  = -- | Asked of every delivery.
    All
  | -- | Asked of a milestone that delivers this.
    Of Kind
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON Scope where toJSON = genericToJSON (enumOptions "" '_')

instance FromJSON Scope where
  parseJSON = withText "Scope" $ \name ->
    if T.toLower name == "all"
      then pure All
      else either (fail . T.unpack) (pure . Of) (kindOfName name)

-- | Whether the item is asked of a milestone that delivers these kinds.
scopeHolds :: Set Kind -> Scope -> Bool
scopeHolds kinds = \case
  All -> True
  Of kind -> Set.member kind kinds

-- | One question of the checklist: what the report must give for it to be
-- answered, what a missing one stops, and which signal says whether the
-- report gives it. The file's other fields (@asked_in@, @examples@,
-- @sources@) are for people, and the code reads none of them.
data ChecklistItem = ChecklistItem
  { itemId :: Text
  -- ^ @EC-G1@, @EC-04@.
  , itemTitle :: Text
  , itemWhen :: Text
  -- ^ In one line, when the item is asked.
  , itemAppliesTo :: [Scope]
  , itemTrigger :: Maybe Condition
  -- ^ Asked only when this condition holds on the milestone. 'Nothing' is
  -- always.
  , itemBlocks :: Condition
  -- ^ Whether a miss of the item stops the review of this milestone.
  , itemAsk :: Text
  -- ^ What the grantee is asked to add, when the item is missing.
  , itemPresentIf :: [Signal]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ChecklistItem where toJSON = genericToJSON (recordOptions "item")

instance FromJSON ChecklistItem where
  parseJSON = withObject "ChecklistItem" $ \o -> do
    ident <- o .: "id"
    title <- o .: "title"
    when' <- o .: "when"
    appliesTo <- o .: "applies_to"
    trigger <- o .:? "trigger"
    blocks <- o .: "blocks"
    ask <- o .: "ask"
    presentIf <- o .: "present_if"
    pure
      ChecklistItem
        { itemId = ident
        , itemTitle = title
        , itemWhen = when'
        , itemAppliesTo = appliesTo
        , itemTrigger = trigger
        , itemBlocks = blocks
        , itemAsk = ask
        , itemPresentIf = presentIf
        }

-- | The whole checklist file.
data Checklist = Checklist
  { checklistVersion :: Text
  , checklistNote :: Text
  , checklistItems :: [ChecklistItem]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Checklist where toJSON = genericToJSON (recordOptions "checklist")

instance FromJSON Checklist where
  parseJSON = withObject "Checklist" $ \o -> do
    version <- o .: "version"
    note <- o .: "note"
    items <- o .: "items"
    pure Checklist{checklistVersion = version, checklistNote = note, checklistItems = items}

-- | Read @criteria/evidence-checklist.json@. Every name in an
-- @applies_to@, a @present_if@, a @trigger@ and a @blocks@ is read by
-- name, so a name the code does not know is the parse's failure; the ids
-- are checked to be distinct, so an item can never be read for another.
loadChecklist :: FilePath -> IO (Either Text Checklist)
loadChecklist path = do
  present <- doesFileExist path
  if not present
    then pure (Left ("no checklist file at " <> T.pack path))
    else do
      outcome <- try (BS.readFile path) :: IO (Either IOException ByteString)
      pure $ case outcome of
        Left why -> Left ("the checklist file could not be read: " <> T.pack (show why))
        Right bytes -> case eitherDecodeStrict' bytes of
          Left err -> Left ("criteria/evidence-checklist.json: " <> T.pack err)
          Right list -> either (\why -> Left ("criteria/evidence-checklist.json: " <> why)) Right (checkNames list)

-- | The ids must be distinct, so an item can never be read for another.
checkNames :: Checklist -> Either Text Checklist
checkNames list = case firstDuplicate (map itemId (checklistItems list)) of
  Just dup -> Left ("two items named " <> dup)
  Nothing -> Right list

firstDuplicate :: Ord a => [a] -> Maybe a
firstDuplicate = go Set.empty
  where
    go _ [] = Nothing
    go seen (x : xs)
      | Set.member x seen = Just x
      | otherwise = go (Set.insert x seen) xs
