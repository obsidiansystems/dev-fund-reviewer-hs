-- | The limits of the model passes of one review: what each pass may use,
-- and what the passes before it left of the review's one cost limit.
module Dfreview.Agent.Budget
  ( budgetLeft
  , budgetFor
  , capsFor
  , spendAfter
  ) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Agent.Pass (Budget (..), PassResult (..))
import Dfreview.Config.Limits (Limits (..), ModelLimits (..), PassCaps)
import Dfreview.Types.Artifacts (PassCost (..), Spend, addPass, spendUsd)

-- | What the review's cost limit leaves after the passes so far.
budgetLeft :: Limits -> Spend -> Double
budgetLeft limits spend =
  max 0 (modelUsdPerReview (limitsModel limits) - spendUsd spend)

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

-- | The review's spend after the pass of this name, which costs nothing when
-- it did not run.
spendAfter :: Text -> Maybe (PassResult s) -> Spend -> Spend
spendAfter name made spend = maybe spend (\result -> addPass (passCostOf name result) spend) made

-- | What a pass cost, for the run's record.
passCostOf :: Text -> PassResult s -> PassCost
passCostOf name result =
  PassCost
    { passCostName = name
    , passCostUsd = resultCostUsd result
    , passCostTurns = resultTurns result
    , passCostStopped = resultStopped result
    }
