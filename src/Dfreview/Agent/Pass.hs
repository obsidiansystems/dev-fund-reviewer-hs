-- | What a model pass is made of: the tools the model may call, the pass
-- itself, what it may spend, and how it ended. 'Dfreview.Agent.Loop' runs
-- a pass; the passes and the tools are written against these types.
module Dfreview.Agent.Pass
  ( Tool (..)
  , Pass (..)
  , Budget (..)
  , PassResult (..)
  , turnCost
  , overBudget
  ) where

import Data.Aeson (Value)
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Config.Limits (PassCaps)
import Dfreview.Config.Prices (Price (..), Usage)

-- | Something the model may call. A tool reads and updates the pass's
-- state and answers with JSON; an answer made by 'failure' tells the
-- model that the call did nothing.
data Tool s = Tool
  { toolName :: Text
  , toolDescription :: Text
  , toolSchema :: Value
  -- ^ The JSON Schema of its input.
  , toolDecision :: Bool
  -- ^ A decision (a verdict, a finish) still runs after the pass's limits are reached; a read does not.
  , toolRun :: s -> Value -> IO (s, Value)
  }

-- | One pass: what the model is told, what it may call, and its limits.
data Pass s = Pass
  { passName :: Text
  , passSystem :: [Text]
  -- ^ The instructions, then the knowledge pack.
  , passFirstMessage :: Text
  , passEffort :: Text
  -- ^ How hard the model should think: @medium@ or @high@.
  , passTools :: [Tool s]
  , passCaps :: PassCaps
  , passFinished :: s -> Bool
  , passReopen :: s -> s
  -- ^ Takes a finish back.
  , passAtLimit :: s -> s
  -- ^ Tells the tools, through the state, that the pass has reached a limit.
  , passLimitNote :: Text
  -- ^ The answer to a read past the tool-call cap: what the model should still decide.
  , passTranscript :: Maybe FilePath
  -- ^ A file the pass appends its conversation to, one JSON object a line.
  }

-- | What is left for a pass to spend.
data Budget = Budget {budgetUsd :: Double, budgetDeadline :: UTCTime}

-- | How a pass ended.
data PassResult s = PassResult
  { resultState :: s
  , resultUsage :: Usage
  , resultCostUsd :: Double
  , resultTurns :: Int
  , resultStopped :: Maybe Text
  -- ^ The limit or failure that ended the pass, when it did not end by itself.
  , resultToolLimit :: Bool
  -- ^ A read was refused because the pass had used its tool calls, so what was decided after that rests on fewer reads.
  }

-- | The most a turn can cost whose request has at most this many tokens:
-- every token at the dearest input rate, and an answer of full length.
turnCost :: Price -> Int -> Int -> Double
turnCost price maxOutput inputTokens =
  ( fromIntegral inputTokens * maximum [priceInput price, priceCacheWrite price, priceCacheRead price]
      + fromIntegral maxOutput * priceOutput price
  )
    / 1e6

-- | Whether what is spent is past what is allowed.
overBudget :: Double -> Double -> Bool
overBudget spent limit = spent > limit
