-- | The plan of the held-out draw: how many milestones are held out and
-- how they are shared between the strata. It fixes the total, the cap and
-- the floor of the sent-back stratum, the lowest confidence each stratum
-- draws, and the kinds in scope. 'defaultPlan' is the plan of
-- @eval/METHOD.md@: 20 issues, up to 10 sent back, at least 1.
module Dfreview.Eval.Draw.Plan
  ( Plan (..)
  , defaultPlan
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Dfreview.Eval.Frame (Confidence (..), Kind (..))

-- | What the draw holds, as @eval/METHOD.md@ fixes it.
data Plan = Plan
  { planTotal :: Int
  , planSentBackCap :: Int
  -- ^ The sent-back stratum takes every eligible issue up to this many;
  -- accepted fills the rest.
  , planSentBackMin :: Int
  -- ^ The draw stops below this many eligible sent-back issues: without
  -- them the eval has no catch share.
  , planMinAccepted :: Confidence
  , planMinSentBack :: Confidence
  -- ^ The lowest confidence each stratum draws. A label below it keeps
  -- the issue out of the pool (eval/METHOD.md section 1, reason 5).
  , planInScope :: [Kind]
  }
  deriving stock (Eq, Show)

-- | The plan of eval/METHOD.md: 20 issues, up to 10 sent back, at least 1.
defaultPlan :: Plan
defaultPlan =
  Plan
    { planTotal = 20
    , planSentBackCap = 10
    , planSentBackMin = 1
    , planMinAccepted = High
    , planMinSentBack = High
    , planInScope = [Project, Da187Monthly]
    }

instance ToJSON Plan where
  toJSON plan =
    object
      [ "total" .= planTotal plan
      , "sentBackCap" .= planSentBackCap plan
      , "sentBackMin" .= planSentBackMin plan
      , "minConfidence" .= object ["accepted" .= planMinAccepted plan, "sent-back" .= planMinSentBack plan]
      , "inScope" .= planInScope plan
      ]

instance FromJSON Plan where
  parseJSON = withObject "Plan" $ \o -> do
    conf <- o .: "minConfidence"
    total <- o .: "total"
    cap <- o .: "sentBackCap"
    minimum' <- o .: "sentBackMin"
    minAccepted <- conf .: "accepted"
    minSentBack <- conf .: "sent-back"
    inScope <- o .: "inScope"
    pure
      Plan
        { planTotal = total
        , planSentBackCap = cap
        , planSentBackMin = minimum'
        , planMinAccepted = minAccepted
        , planMinSentBack = minSentBack
        , planInScope = inScope
        }
