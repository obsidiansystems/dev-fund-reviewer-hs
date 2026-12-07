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
  , Sizes (..)
  , sizes
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value (String), genericParseJSON, genericToJSON, withText)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Draw.Plan
import Dfreview.Eval.Frame
import Dfreview.Eval.Ledger
import Dfreview.Json (recordOptions)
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

instance ToJSON RefusalReason where toJSON = String . refusalName

instance FromJSON RefusalReason where
  parseJSON = withText "RefusalReason" $ \name ->
    maybe (fail ("unknown refusal reason " <> T.unpack name)) pure (lookup name [(refusalName r, r) | r <- [minBound .. maxBound]])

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
stratumOf plan issue = case frameIssueLabel issue of
  Just LabelAccepted
    | admitted (planMinAccepted plan) -> Just Accepted
  Just LabelSentBack
    | admitted (planMinSentBack plan) -> Just SentBack
  _ -> Nothing
  where
    -- High is the first constructor, so "at least as confident" is @<=@.
    admitted lowest = maybe False (<= lowest) (frameIssueConfidence issue)

-- | The eligible issues of each stratum, in frame order, and every other
-- issue with the first reason it is refused.
data Pool = Pool
  { poolAccepted :: [FrameIssue]
  , poolSentBack :: [FrameIssue]
  , poolRefused :: [Refused]
  }
  deriving stock (Eq, Show)

-- | The pool of a frame and a ledger under a plan. Issues are read in
-- number order, and each is refused with its first reason.
pool :: Plan -> Frame -> Ledger -> Pool
pool plan frame ledger =
  foldl step Pool{poolAccepted = [], poolSentBack = [], poolRefused = []} (sortOn frameIssueNumber (frameIssues frame))
  where
    excl = exclusionsOf ledger
    usedSet = used ledger
    twins =
      Map.fromListWith
        (<>)
        [(k, [frameIssueNumber i]) | i <- frameIssues frame, Just k <- [frameIssueMilestone i]]
    step p issue
      | Just cats <- Map.lookup n excl = refuse RefExcluded (Just cats)
      | not (null via) = refuse RefSameMilestone (Just (map (T.pack . show) via))
      | frameIssueKind issue `notElem` planInScope plan = refuse RefOutOfScope (Just [kindName])
      | frameIssueLabel issue `notElem` [Just LabelAccepted, Just LabelSentBack] = refuse RefNoStratum (Just [labelName])
      | otherwise = case stratumOf plan issue of
          Nothing -> refuse RefLowConfidence (Just [confName])
          Just _ | not delivered -> refuse RefNoDelivery Nothing
          Just Accepted -> p{poolAccepted = poolAccepted p <> [issue]}
          Just SentBack -> p{poolSentBack = poolSentBack p <> [issue]}
      where
        refuse reason detail =
          p{poolRefused = poolRefused p <> [Refused{refusedNumber = n, refusedReason = reason, refusedDetail = detail}]}
        n = frameIssueNumber issue
        via = [t | Just k <- [frameIssueMilestone issue], t <- fromMaybe [] (Map.lookup k twins), t /= n, Set.member t usedSet]
        kindName = case frameIssueKind issue of
          Project -> "project"
          Da187Monthly -> "da-187-monthly"
          DaMaintenance -> "da-maintenance"
          NotAMilestone -> "not-a-milestone"
        labelName = case frameIssueLabel issue of
          Just LabelAccepted -> "accepted"
          Just LabelSentBack -> "sent-back"
          Just LabelClosedNotAccepted -> "closed-not-accepted"
          Nothing -> "none"
        confName = case frameIssueConfidence issue of
          Just High -> "high"
          Just Medium -> "medium"
          Nothing -> "none"
        delivered = case frameIssueDelivery issue of
          Just d -> deliveryId d > 0
          Nothing -> False

-- | How many of each stratum the draw takes.
data Sizes = Sizes
  { sizesAccepted :: Int
  , sizesSentBack :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Sizes where toJSON = genericToJSON (recordOptions "sizes")
instance FromJSON Sizes where parseJSON = genericParseJSON (recordOptions "sizes")

-- | The stratum sizes for the eligible counts (METHOD section 4). Left
-- when the pool cannot fill the plan, or holds too few sent-back issues.
sizes :: Plan -> Sizes -> Either Text Sizes
sizes plan eligible
  | sentBack < planSentBackMin plan =
      Left
        ( "the frame has "
            <> count (sizesSentBack eligible)
            <> " eligible sent-back issues; the draw needs at least "
            <> count (planSentBackMin plan)
            <> ", or the eval has no catch share. See eval/METHOD.md section 5."
        )
  | accepted > sizesAccepted eligible =
      Left
        ( "the frame has "
            <> count (sizesSentBack eligible)
            <> " eligible sent-back and "
            <> count (sizesAccepted eligible)
            <> " eligible accepted issues; "
            <> count (planTotal plan)
            <> " are needed ("
            <> count sentBack
            <> " sent-back and "
            <> count accepted
            <> " accepted). See eval/METHOD.md section 5."
        )
  | otherwise = Right Sizes{sizesAccepted = accepted, sizesSentBack = sentBack}
  where
    sentBack = min (planSentBackCap plan) (sizesSentBack eligible)
    accepted = planTotal plan - sentBack
    count = T.pack . show
