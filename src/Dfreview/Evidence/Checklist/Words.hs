-- | The words of @criteria/evidence-checklist.json@: the kinds of
-- milestone an item applies to, the signals code looks for in a report,
-- and the conditions under which an item applies, each with the name the
-- file gives it.
module Dfreview.Evidence.Checklist.Words
  ( -- * What the milestone delivers
    Kind (..)
  , kindsOf
  , kindWord
  , kindOfName

    -- * The names the items use
  , Signal (..)
  , Condition (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericToJSON, withText)
import Data.List (find)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (enumOptions)
import GHC.Generics (Generic)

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
