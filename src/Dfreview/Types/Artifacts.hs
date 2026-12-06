-- | The files of a run folder. Each job of a review reads the files of the
-- jobs before it and writes one of its own ("Dfreview.Artifact" reads and
-- writes them by digest).
module Dfreview.Types.Artifacts
  ( -- * Model spend
    PassCost (..)
  , Spend (..)
  , noSpend
  , addPass

    -- * What to write on GitHub
  , CommentWrite (..)
  , Reaction (..)
  , BoardOutcome (..)

    -- * One file per job
  , StartArtifact (..)
  , ChecksArtifact (..)
  , EvidenceArtifact (..)
  , InvestigateArtifact (..)
  , AssessArtifact (..)
  , FinalArtifact (..)
  , PublishRecord (..)
  , Manifest (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Json (enumOptions, recordOptions)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Claim (VerifiedClaim)
import Dfreview.Types.Evidence (Completeness, EvidenceMap)
import Dfreview.Types.Gate (GateResult)
import Dfreview.Types.Milestone (Context)
import Dfreview.Types.People (Tagging)
import Dfreview.Types.Run (BotInfo, RunInfo)
import Dfreview.Types.Sandbox (QueuedRun)
import Dfreview.Types.State (BotState)
import Dfreview.Types.Verdict (Assessment, ItemVerdict)
import GHC.Generics (Generic)

-- | What one model pass cost.
data PassCost = PassCost
  { passCostName :: Text
  , passCostUsd :: Double
  , passCostTurns :: Int
  , passCostStopped :: Maybe Text
  -- ^ The limit that ended the pass, if one did.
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

-- | A comment to post, or to edit when its id is known.
data CommentWrite = CommentWrite
  { commentWriteId :: Maybe Int
  , commentWriteBody :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CommentWrite where toJSON = genericToJSON (recordOptions "commentWrite")
instance FromJSON CommentWrite where parseJSON = genericParseJSON (recordOptions "commentWrite")

data Reaction = Reaction
  { reactionComment :: Int
  , reactionContent :: Text
  -- ^ @eyes@, @rocket@, @+1@ or @confused@.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Reaction where toJSON = genericToJSON (recordOptions "reaction")
instance FromJSON Reaction where parseJSON = genericParseJSON (recordOptions "reaction")

-- | The two outcomes that move a milestone on the board. Their column
-- names are in @config/board.json@.
data BoardOutcome = EvidenceIncomplete | ReviewPosted
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON BoardOutcome where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON BoardOutcome where parseJSON = genericParseJSON (enumOptions "" '-')

-- | @start.json@: whether the run goes on, and who is who for all of it.
data StartArtifact = StartArtifact
  { startIssue :: Int
  , startRun :: RunInfo
  , startGo :: Bool
  , startReason :: Text
  -- ^ Why the run goes on or does not, in one sentence.
  , startDeadline :: UTCTime
  -- ^ No model turn and no build starts after it.
  , startAsOf :: Maybe UTCTime
  -- ^ For a measurement of a past milestone: the review sees the issue
  -- only up to this time.
  , startBot :: BotInfo
  , startState :: BotState
  -- ^ The bot's state with this run entered.
  , startComment :: Maybe CommentWrite
  -- ^ The bot comment with its new status line, for the writer to post.
  , startOnFailure :: Maybe CommentWrite
  -- ^ What the writer posts if a later job fails: this run refunded and
  -- a status line that says the run could not finish.
  , startReaction :: Maybe Reaction
  , startGrantees :: [Text]
  , startChampions :: [Text]
  , startReviewers :: [Text]
  -- ^ The listed reviewers' logins, lower case.
  , startTagging :: Tagging
  , startAreas :: [Text]
  -- ^ The SIG areas of the proposal, as keys of the tagging list.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON StartArtifact where toJSON = genericToJSON (recordOptions "start")
instance FromJSON StartArtifact where parseJSON = genericParseJSON (recordOptions "start")

-- | @checks.json@: everything decided without a model.
data ChecksArtifact = ChecksArtifact
  { checksContext :: Context
  , checksChecks :: [Check]
  , checksGates :: [GateResult]
  , checksNotes :: [Text]
  , checksReportHash :: Text
  , checksUnchanged :: Bool
  -- ^ A run of the daily pass found the report as the posted review read
  -- it. No later job runs.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ChecksArtifact where toJSON = genericToJSON (recordOptions "checks")
instance FromJSON ChecksArtifact where parseJSON = genericParseJSON (recordOptions "checks")

-- | @evidence.json@
data EvidenceArtifact = EvidenceArtifact
  { evidenceCompleteness :: Completeness
  , evidenceMap :: Maybe EvidenceMap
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

-- | @investigate.json@: the first pass's draft verdicts and the runs it
-- asked for. (@queued.json@ holds the same 'QueuedRun's alone, for the
-- test host.)
data InvestigateArtifact = InvestigateArtifact
  { investigateVerdicts :: [ItemVerdict]
  , investigateClaims :: [VerifiedClaim]
  , investigateQueued :: [QueuedRun]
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

-- | @final.json@: all that the publish job writes. The writer checks it
-- again and adds nothing.
data FinalArtifact = FinalArtifact
  { finalIssue :: Int
  , finalRun :: Int
  , finalPost :: Bool
  -- ^ False for a measurement, which posts nothing.
  , finalComment :: CommentWrite
  , finalCc :: Maybe Text
  -- ^ A second, short comment that tags people for the heads-ups.
  , finalAllowTags :: [Text]
  -- ^ The only logins a cc comment may tag: the champion and the
  -- tagging list.
  , finalBoard :: Maybe BoardOutcome
  , finalReaction :: Maybe Reaction
  , finalState :: BotState
  , finalReportChangedAt :: Maybe UTCTime
  -- ^ When the delivery report last changed. A person's move of the board
  -- Status stands until the report changes after it.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FinalArtifact where toJSON = genericToJSON (recordOptions "final")
instance FromJSON FinalArtifact where parseJSON = genericParseJSON (recordOptions "final")

-- | @publish.json@: what the writer wrote, or in a dry run would write.
data PublishRecord = PublishRecord
  { publishIssue :: Int
  , publishRun :: Int
  , publishDryRun :: Bool
  , publishWrites :: [Text]
  , publishBoard :: Text
  -- ^ What became of the board Status, in words.
  , publishError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PublishRecord where toJSON = genericToJSON (recordOptions "publish")
instance FromJSON PublishRecord where parseJSON = genericParseJSON (recordOptions "publish")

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
