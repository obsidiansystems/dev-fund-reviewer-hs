-- | The files a review's jobs pass to one another. Each job reads the files
-- of the jobs before it and writes one of its own ("Dfreview.Artifact" reads
-- and writes them by digest).
module Dfreview.Types.Artifacts
  ( -- * Model spend
    PassCost (..)
  , Spend (..)
  , noSpend
  , addPass
  , judgingPasses
  , spendUsd

    -- * One file per job
  , StaticAnalysisArtifact (..)
  , UnreadRepo (..)
  , EvidenceArtifact (..)
  , droppedAsks
  , InvestigateArtifact (..)
  , AssessArtifact (..)
  , Manifest (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Evidence.Checklist (Checklist)
import Dfreview.Json (emptyWhenMissing, recordOptions)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Claim (ClaimInput, VerifiedClaim)
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), DroppedAsk (..), EvidenceMap (..), ItemState (..))
import Dfreview.Types.Gate (GateResult)
import Dfreview.Types.Milestone (Context)
import Dfreview.Types.Run (BotInfo, RunInfo)
import Dfreview.Types.Sandbox (QueuedRun)
import Dfreview.Types.Verdict (Assessment, ItemVerdict)
import GHC.Generics (Generic)

-- | What one model pass cost.
data PassCost = PassCost
  { passCostName :: Text
  , passCostUsd :: Double
  , passCostTurns :: Int
  , passCostStopped :: Maybe Text
  -- ^ The limit or the failure that ended the pass, if one did.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PassCost where toJSON = genericToJSON (recordOptions "passCost")
instance FromJSON PassCost where parseJSON = genericParseJSON (recordOptions "passCost")

-- | The model spend of a review so far. Every model job starts from the
-- spend the job before it wrote, so all passes share one limit.
newtype Spend = Spend {spendPasses :: [PassCost]}
  deriving stock (Eq, Show, Generic)

instance ToJSON Spend where toJSON = genericToJSON (recordOptions "spend")
instance FromJSON Spend where parseJSON = genericParseJSON (recordOptions "spend")

-- | No model spend yet.
noSpend :: Spend
noSpend = Spend []

-- | Add one pass's cost to the spend.
addPass :: PassCost -> Spend -> Spend
addPass pass (Spend passes) = Spend (passes <> [pass])

-- | The passes that judge the criteria, in the order they ran. The evidence
-- pass judges none.
judgingPasses :: Spend -> [PassCost]
judgingPasses = filter ((/= "evidence") . passCostName) . spendPasses

-- | What the passes cost together, in US dollars.
spendUsd :: Spend -> Double
spendUsd = sum . map passCostUsd . spendPasses

-- | @checks.json@: everything decided without a model.
data StaticAnalysisArtifact = StaticAnalysisArtifact
  { checksContext :: Context
  , checksUnlinked :: [Text]
  -- ^ With no delivery report of the grantee set, the accounts outside the
  -- grant that posted one, which a listed reviewer can link. The review
  -- reads none of it.
  , checksUnlinkedCommenters :: [Text]
  -- ^ With nothing read as the delivery, the accounts not linked to the
  -- grant that posted a comment with a link or a picture, the newest comment
  -- first. The review reads none of it, and names them only when
  -- 'checksUnlinked' is empty.
  , checksBareComments :: [Text]
  -- ^ With nothing read as the delivery, the addresses of the grantee's
  -- comments with neither a link nor a picture. The review reads none of
  -- them, and gives their number only when 'checksUnlinked' is empty.
  , checksChecklist :: Checklist
  -- ^ The evidence checklist policy, loaded from @criteria/evidence-checklist.json@.
  , checksChecks :: [Check]
  , checksGates :: [GateResult]
  , checksNotes :: [Text]
  , checksUnread :: [UnreadRepo]
  -- ^ The delivered repositories whose code the checks could not read.
  , checksReportHash :: Text
  , checksUnchanged :: Bool
  -- ^ A run of the daily pass found the report as the posted review read
  -- it. No later job runs.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON StaticAnalysisArtifact where toJSON = genericToJSON (recordOptions "checks")

-- | A file written by an older build, which the eval may read from a past
-- run folder, has no @unlinked@, @unlinkedCommenters@, @bareComments@ or
-- @unread@; it reads as one with none.
instance FromJSON StaticAnalysisArtifact where
  parseJSON =
    genericParseJSON (recordOptions "checks")
      . emptyWhenMissing "unlinked"
      . emptyWhenMissing "unlinkedCommenters"
      . emptyWhenMissing "bareComments"
      . emptyWhenMissing "unread"

-- | A delivered repository whose code the checks could not read, and why.
data UnreadRepo = UnreadRepo
  { unreadRepo :: Text
  , unreadWhy :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON UnreadRepo where toJSON = genericToJSON (recordOptions "unread")
instance FromJSON UnreadRepo where parseJSON = genericParseJSON (recordOptions "unread")

-- | @evidence.json@
data EvidenceArtifact = EvidenceArtifact
  { evidenceCompleteness :: Completeness
  , evidenceMap :: Maybe EvidenceMap
  , evidenceModel :: Maybe Text
  -- ^ The model that was asked for the map, if one was.
  , evidenceStop :: Bool
  -- ^ The evidence falls short and the run may not go past that: the
  -- review ends here and posts what is missing.
  , evidenceAiSkipped :: Maybe Text
  -- ^ Why no model was called, if none was.
  , evidenceSpend :: Spend
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON EvidenceArtifact where toJSON = genericToJSON (recordOptions "evidence")
instance FromJSON EvidenceArtifact where parseJSON = genericParseJSON (recordOptions "evidence")

-- | The items that the evidence pass dropped, in the checklist's order,
-- each with why the report need not add it. One that stops the review is
-- asked for all the same, so it is not among them.
droppedAsks :: EvidenceArtifact -> [(CheckedItem, DroppedAsk)]
droppedAsks evidence =
  [ (item, ask)
  | Just made <- [evidenceMap evidence]
  , item <- completenessItems (evidenceCompleteness evidence)
  , checkedState item == Present
  , ask <- evidenceMapDropped made
  , droppedItem ask == checkedId item
  ]

-- | @investigate.json@: the first pass's draft verdicts and the runs it
-- asked for. (@queued.json@ holds the same 'QueuedRun's alone, for the
-- test host.)
data InvestigateArtifact = InvestigateArtifact
  { investigateVerdicts :: [ItemVerdict]
  , investigateClaims :: [VerifiedClaim]
  , investigateQueued :: [QueuedRun]
  , investigateSteps :: Map Text ClaimInput
  -- ^ The line of the team's that each run follows, by the run's id. It
  -- stays out of 'QueuedRun', so that the plan the test host signs its
  -- result for is the same with it as without it.
  , investigateAiSkipped :: Maybe Text
  , investigateSpend :: Spend
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON InvestigateArtifact where toJSON = genericToJSON (recordOptions "investigate")
instance FromJSON InvestigateArtifact where parseJSON = genericParseJSON (recordOptions "investigate")

-- | @assess.json@
data AssessArtifact = AssessArtifact
  { assessAssessment :: Maybe Assessment
  , assessAiSkipped :: Maybe Text
  , assessSandboxRefused :: Maybe Text
  -- ^ Why the test host's result was not used, if it was not.
  , assessSpend :: Spend
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON AssessArtifact where toJSON = genericToJSON (recordOptions "assess")
instance FromJSON AssessArtifact where parseJSON = genericParseJSON (recordOptions "assess")

-- | @manifest.json@: the record of a run, written whatever happened in it.
-- Monthly totals of runs, builds and model spend are counted from these.
data Manifest = Manifest
  { manifestIssue :: Int
  , manifestRun :: RunInfo
  , manifestBot :: BotInfo
  , manifestFinishedAt :: UTCTime
  , manifestOutcome :: Text
  , manifestModel :: Maybe Text
  , manifestSpend :: Spend
  , manifestBuilds :: Int
  -- ^ Runs in the test environment.
  , manifestArtifacts :: Map Text Text
  -- ^ The sha256 of each file of the run folder.
  , manifestInstructions :: Map Text Text
  -- ^ The sha256 of each instruction folder: prompts, knowledge,
  -- criteria and config.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Manifest where toJSON = genericToJSON (recordOptions "manifest")
instance FromJSON Manifest where parseJSON = genericParseJSON (recordOptions "manifest")
