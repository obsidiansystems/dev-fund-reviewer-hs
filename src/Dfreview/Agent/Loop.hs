-- | STUB
module Dfreview.Agent.Loop
  ( Model (..), modelFromEnv
  , Tool (..), Pass (..), Budget (..), PassResult (..), runPass
  ) where

import Data.Aeson (Value)
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Config (Limits, PassCaps, Price, Root, Usage)

-- | A model that answers one turn. Tests give one that replays scripted answers.
data Model = Model
  { modelId :: Text
  , modelPrice :: Price
  , modelTurn :: Value -> IO (Either Text Value)
  -- ^ A Messages API request body to its response body.
  }

-- | The model of @config/limits.json@ with the credentials of the environment, or why no model is called.
modelFromEnv :: Root -> Limits -> IO (Either Text Model)
modelFromEnv = error "stub"

-- | Something the model may call. A tool reads and updates the pass's state and answers with JSON.
data Tool s = Tool
  { toolName :: Text
  , toolDescription :: Text
  , toolSchema :: Value
  -- ^ The JSON Schema of its input.
  , toolDecision :: Bool
  -- ^ A decision (a verdict, finish) still runs after the pass's limits are reached; a read does not.
  , toolRun :: s -> Value -> IO (s, Value)
  }

data Pass s = Pass
  { passName :: Text
  , passSystem :: [Text]
  -- ^ The instructions, then the knowledge pack.
  , passFirstMessage :: Text
  , passTools :: [Tool s]
  , passCaps :: PassCaps
  , passFinished :: s -> Bool
  }

-- | What is left for a pass to spend.
data Budget = Budget {budgetUsd :: Double, budgetDeadline :: UTCTime}

data PassResult s = PassResult
  { resultState :: s
  , resultUsage :: Usage
  , resultCostUsd :: Double
  , resultTurns :: Int
  , resultStopped :: Maybe Text
  -- ^ The limit that ended the pass, when it did not end by itself.
  }

runPass :: Model -> Budget -> Pass s -> s -> IO (PassResult s)
runPass = error "stub"
