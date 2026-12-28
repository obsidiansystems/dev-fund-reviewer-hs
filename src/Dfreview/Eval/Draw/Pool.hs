-- | The pool the draw is made from: which issues of the frame are eligible,
-- in which stratum each of them is, and why the others are refused. Issues
-- are read in number order, and each refused issue keeps its first reason
-- and any detail. 'Sizes' says how many are drawn from each stratum, as
-- 'sizes' computes them from the eligible counts.
module Dfreview.Eval.Draw.Pool
  ( RefusalReason (..)
  , refusalName
  , Refused (..)
  , stratumOf
  , Pool (..)
  , pool
  , poolStrata
  , Sizes (..)
  , sizesPerStratum
  , eligibleCounts
  , drawSizes
  ) where

import Control.Monad (guard)
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Draw.Plan
import Dfreview.Eval.Frame
import Dfreview.Eval.Ledger
import Dfreview.Json (enumParseJSON, enumToJSON, recordOptions)
import GHC.Generics (Generic)

-- | Why an issue is not in the pool, in the order the pool refuses.
data RefusalReason
  = -- | Any category of the ledger.
    RefExcluded
  | -- | Another issue of the same milestone key is used.
    RefSameMilestone
  | -- | A kind outside the pool.
    RefOutOfScope
  | -- | A label in neither stratum.
    RefNoStratum
  | -- | A confidence below the stratum's plan.
    RefLowConfidence
  | -- | No delivery comment, or none with a comment id.
    RefNoDelivery
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | The reason's name, as @eval/heldout.json@ writes it.
refusalName :: RefusalReason -> Text
refusalName = \case
  RefExcluded -> "excluded"
  RefSameMilestone -> "same-milestone"
  RefOutOfScope -> "out-of-scope"
  RefNoStratum -> "no-stratum"
  RefLowConfidence -> "low-confidence"
  RefNoDelivery -> "no-delivery"

instance ToJSON RefusalReason where toJSON = enumToJSON refusalName
instance FromJSON RefusalReason where parseJSON = enumParseJSON "refusal reason" refusalName

-- | An issue the pool refuses, with its first reason and any detail.
data Refused = Refused
  { refusedNumber :: Int
  , refusedReason :: RefusalReason
  , refusedDetail :: Maybe [Text]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Refused where toJSON = genericToJSON (recordOptions "refused")
instance FromJSON Refused where parseJSON = genericParseJSON (recordOptions "refused")

-- | Which stratum the plan draws an issue from: the label of one, at the
-- plan's lowest confidence for that stratum or above, and nothing else.
stratumOf :: Plan -> FrameIssue -> Maybe Stratum
stratumOf plan issue = do
  stratum <- labelStratum =<< frameIssueLabel issue
  confidence <- frameIssueConfidence issue
  stratum <$ guard (confidence >= forStratum stratum (planMinConfidence plan))

-- | The eligible issues of each stratum, in frame order, and every other
-- issue with the first reason it is refused.
data Pool = Pool
  { poolAccepted :: [FrameIssue]
  , poolSentBack :: [FrameIssue]
  , poolRefused :: [Refused]
  }
  deriving stock (Eq, Show)

-- | The pool of a frame and a ledger under a plan. Each issue is judged
-- on its own ('judge'); the eligible ones keep the frame's order, which is
-- issue-number order for a frame from 'readFrame'.
pool :: Plan -> Frame -> Ledger -> Pool
pool plan frame ledger =
  Pool
    { poolAccepted = [i | (i, Right Accepted) <- judged]
    , poolSentBack = [i | (i, Right SentBack) <- judged]
    , poolRefused = [r | (_, Left r) <- judged]
    }
  where
    lookups = lookupsOf frame ledger
    judged = [(i, judge plan lookups i) | i <- frameIssues frame]

-- | What 'judge' looks up about other issues: the ledger's reasons, the
-- issues the teams used, and each milestone key's issues in the frame.
data Lookups = Lookups
  { reasonsByIssue :: Map.Map Int [Text]
  , used :: Set.Set Int
  , issuesByMilestone :: Map.Map Text [Int]
  }

lookupsOf :: Frame -> Ledger -> Lookups
lookupsOf frame ledger =
  Lookups
    { reasonsByIssue = exclusionReasons ledger
    , used = usedIssues ledger
    , issuesByMilestone =
        Map.fromListWith (<>) [(k, [n]) | (n, k) <- frameKeys frame]
    }

-- | One issue's place in the pool: the stratum it is eligible for, or its
-- first reason to be refused, tried in 'RefusalReason' order.
judge :: Plan -> Lookups -> FrameIssue -> Either Refused Stratum
judge plan lookups issue
  | Just categories <- Map.lookup n (reasonsByIssue lookups) = refuse RefExcluded (Just categories)
  | not (null usedTwins) = refuse RefSameMilestone (Just (map (T.pack . show) usedTwins))
  | frameIssueKind issue `notElem` planInScope plan = refuse RefOutOfScope (Just [kindName (frameIssueKind issue)])
  | otherwise = case labelStratum =<< frameIssueLabel issue of
      Nothing -> refuse RefNoStratum (Just [maybe "none" labelName (frameIssueLabel issue)])
      Just stratum
        | not (confident stratum) -> refuse RefLowConfidence (Just [maybe "none" confidenceName (frameIssueConfidence issue)])
        | not delivered -> refuse RefNoDelivery Nothing
        | otherwise -> Right stratum
  where
    n = frameIssueNumber issue
    refuse reason detail = Left Refused{refusedNumber = n, refusedReason = reason, refusedDetail = detail}
    usedTwins =
      [ t
      | Just k <- [frameIssueMilestone issue]
      , t <- Map.findWithDefault [] k (issuesByMilestone lookups)
      , t /= n
      , Set.member t (used lookups)
      ]
    confident stratum = any (>= forStratum stratum (planMinConfidence plan)) (frameIssueConfidence issue)
    delivered = any ((> 0) . deliveryId) (frameIssueDelivery issue)

-- | How many of each stratum the draw takes.
data Sizes = Sizes
  { sizesAccepted :: Int
  , sizesSentBack :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Sizes where toJSON = genericToJSON (recordOptions "sizes")
instance FromJSON Sizes where parseJSON = genericParseJSON (recordOptions "sizes")

-- | The eligible issues of the pool, by stratum.
poolStrata :: Pool -> PerStratum [FrameIssue]
poolStrata p = PerStratum{forAccepted = poolAccepted p, forSentBack = poolSentBack p}

-- | The sizes, by stratum.
sizesPerStratum :: Sizes -> PerStratum Int
sizesPerStratum z = PerStratum{forAccepted = sizesAccepted z, forSentBack = sizesSentBack z}

-- | How many issues of each stratum the pool holds.
eligibleCounts :: Pool -> Sizes
eligibleCounts p = Sizes{sizesAccepted = length (poolAccepted p), sizesSentBack = length (poolSentBack p)}

-- | How many of each stratum the draw takes, from the eligible counts
-- (METHOD section 3). Left when the pool cannot fill the plan, or holds too
-- few sent-back issues.
drawSizes :: Plan -> Sizes -> Either Text Sizes
drawSizes plan eligible
  | sentBack < planSentBackMin plan =
      Left
        ( "the pool has "
            <> count (sizesSentBack eligible)
            <> " eligible sent-back issues; the draw needs at least "
            <> count (planSentBackMin plan)
            <> ", or the eval has no catch share. See eval/METHOD.md section 3."
        )
  | accepted > sizesAccepted eligible =
      Left
        ( "the pool has "
            <> count (sizesSentBack eligible)
            <> " eligible sent-back and "
            <> count (sizesAccepted eligible)
            <> " eligible accepted issues; "
            <> count (planTotal plan)
            <> " are needed ("
            <> count sentBack
            <> " sent-back and "
            <> count accepted
            <> " accepted). See eval/METHOD.md section 3."
        )
  | otherwise = Right Sizes{sizesAccepted = accepted, sizesSentBack = sentBack}
  where
    sentBack = min (planSentBackCap plan) (sizesSentBack eligible)
    accepted = planTotal plan - sentBack
    count = T.pack . show
