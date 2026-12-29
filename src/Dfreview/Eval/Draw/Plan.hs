-- | The plan of the held-out draw: how many milestones are held out and
-- how they are shared between the strata. It fixes the total, the cap and
-- the floor of the sent-back stratum, the lowest confidence each stratum
-- draws, and the kinds in scope. 'defaultPlan' is the plan of
-- @eval/METHOD.md@: 20 issues, up to 10 sent back, at least 1.
module Dfreview.Eval.Draw.Plan
  ( -- * One value per stratum
    PerStratum (..)
  , forStratum

    -- * The plan
  , Plan (..)
  , defaultPlan
  , planProblems
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Frame (Confidence (..), Kind (..), Stratum (..))

-- | One value for each stratum, as the JSON writes it:
-- @{"accepted": …, "sent-back": …}@.
data PerStratum a = PerStratum
  { forAccepted :: a
  , forSentBack :: a
  }
  deriving stock (Eq, Show, Functor, Foldable)

-- | Pairs the strata field by field: @f <$> sizes <*> issues@ applies each
-- stratum's function to the same stratum's value.
instance Applicative PerStratum where
  pure x = PerStratum x x
  PerStratum f g <*> PerStratum x y = PerStratum (f x) (g y)

-- | The value of one stratum.
forStratum :: Stratum -> PerStratum a -> a
forStratum = \case
  Accepted -> forAccepted
  SentBack -> forSentBack

instance ToJSON a => ToJSON (PerStratum a) where
  toJSON p = object ["accepted" .= forAccepted p, "sent-back" .= forSentBack p]

instance FromJSON a => FromJSON (PerStratum a) where
  parseJSON = withObject "PerStratum" $ \o -> PerStratum <$> o .: "accepted" <*> o .: "sent-back"

-- | What the draw holds, as @eval/METHOD.md@ fixes it.
data Plan = Plan
  { planTotal :: Int
  , planSentBackCap :: Int
  -- ^ The sent-back stratum takes every eligible issue up to this many;
  -- accepted fills the rest.
  , planSentBackMin :: Int
  -- ^ The draw stops below this many eligible sent-back issues: without
  -- them the eval has no catch share.
  , planMinConfidence :: PerStratum Confidence
  -- ^ The lowest confidence each stratum draws. A label below it keeps
  -- the issue out of the pool (eval/METHOD.md section 1, reason 5).
  , planInScope :: [Kind]
  }
  deriving stock (Eq, Show)

-- | The plan of eval/METHOD.md: 20 issues, up to 10 sent back, at least 1,
-- high-confidence labels only.
defaultPlan :: Plan
defaultPlan =
  Plan
    { planTotal = 20
    , planSentBackCap = 10
    , planSentBackMin = 1
    , planMinConfidence = PerStratum{forAccepted = High, forSentBack = High}
    , planInScope = [Project, Da187Monthly]
    }

-- | What makes a plan impossible to draw; empty for a plan that can be.
-- The sent-back floor must not exceed its cap, nor the cap the total.
planProblems :: Plan -> [Text]
planProblems plan =
  ["the total, " <> count (planTotal plan) <> ", is not positive" | planTotal plan <= 0]
    <> ["the sent-back floor, " <> count (planSentBackMin plan) <> ", is negative" | planSentBackMin plan < 0]
    <> [ "the sent-back floor, " <> count (planSentBackMin plan) <> ", is above its cap, " <> count (planSentBackCap plan)
       | planSentBackMin plan > planSentBackCap plan
       ]
    <> [ "the sent-back cap, " <> count (planSentBackCap plan) <> ", is above the total, " <> count (planTotal plan)
       | planSentBackCap plan > planTotal plan
       ]
    <> ["no kind is in scope" | null (planInScope plan)]
  where
    count = T.pack . show

instance ToJSON Plan where
  toJSON plan =
    object
      [ "total" .= planTotal plan
      , "sentBackCap" .= planSentBackCap plan
      , "sentBackMin" .= planSentBackMin plan
      , "minConfidence" .= planMinConfidence plan
      , "inScope" .= planInScope plan
      ]

-- | A plan as @eval/heldout.json@ holds it; an impossible one is refused.
instance FromJSON Plan where
  parseJSON = withObject "Plan" $ \o -> do
    plan <- Plan <$> o .: "total" <*> o .: "sentBackCap" <*> o .: "sentBackMin" <*> o .: "minConfidence" <*> o .: "inScope"
    case planProblems plan of
      [] -> pure plan
      problems -> fail ("an impossible plan: " <> T.unpack (T.intercalate "; " problems))
