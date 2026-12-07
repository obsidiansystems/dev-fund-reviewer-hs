-- | The limits of the model passes of one review: what each pass may use,
-- and what the passes before it left of the review's one cost limit.
module Dfreview.Agent.Budget
  ( budgetLeft
  , budgetFor
  , capsFor
  , passCostOf
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Agent.Pass (Budget (..), PassResult (..))
import Dfreview.Config.Limits (Limits (..), ModelLimits (..), PassCaps)
import Dfreview.Types.Artifacts (PassCost (..), Spend (..))

-- | What the review's cost limit leaves after the passes so far.
budgetLeft :: Limits -> Spend -> Double
budgetLeft limits (Spend passes) =
  max 0 (modelUsdPerReview (limitsModel limits) - sum (map passCostUsd passes))

-- | The budget of the next pass: what is left of the cost limit, and the
-- review's deadline.
budgetFor :: Limits -> UTCTime -> Spend -> Budget
budgetFor limits deadline spend = Budget{budgetUsd = budgetLeft limits spend, budgetDeadline = deadline}

-- | The caps of one pass from @config/limits.json@. A pass the file does
-- not name cannot run, so the job fails.
capsFor :: Limits -> Text -> IO PassCaps
capsFor limits name =
  maybe (fail ("config/limits.json has no caps for the pass " <> T.unpack name)) pure $
    Map.lookup name (modelPasses (limitsModel limits))

-- | What a pass cost, for the run's record.
passCostOf :: Text -> PassResult s -> PassCost
passCostOf name result =
  PassCost
    { passCostName = name
    , passCostUsd = resultCostUsd result
    , passCostTurns = resultTurns result
    , passCostStopped = resultStopped result
    }
