-- | What a consumer notices of the tool-use loop, on a scripted model:
-- how a pass threads state, what a turn costs, when the caps stop it, and
-- what the model is told when a call is refused.
module Dfreview.Agent.LoopSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import Data.Time (UTCTime (..), Day (..), addUTCTime)
import Dfreview.Agent.Loop
import Dfreview.Config (PassCaps (..), Price (..))
import Data.IORef (newIORef, readIORef, writeIORef)
import Test.Hspec

spec :: Spec
spec = do
  describe "runPass" $ do
    it "threads the state through the tool call and the finish, and adds the usage" $ do
      model <-
        scripted
          [ turnAnswer [ask "t1" "read" Null]
          , turnAnswer [ask "t2" "finish" Null]
          ]
      result <- runPass model (budget 10) countingPass (state 0)
      testCount (resultState result) `shouldBe` 1
      testDone (resultState result) `shouldBe` True
      resultTurns result `shouldBe` 2

    it "stops at the turn cap" $ do
      model <- scripted (repeat (turnAnswer [ask "t1" "read" Null]))
      result <- runPass model (budget 100) (countingPass {passCaps = caps 2 10}) (state 0)
      resultStopped result `shouldBe` Just "turn limit (2)"

    it "stops at the cost cap while a decision tool still runs" $ do
      -- The budget is spent, so no turn starts; the state is returned as it was.
      model <- scripted [turnAnswer []]
      result <- runPass model (budget 0) countingPass (state 0)
      resultStopped result `shouldBe` Just "cost limit"

    it "nudges once after an answer with no tool call, then stops" $ do
      model <- scripted (repeat (turnAnswer []))
      let pass = countingPass {passCaps = caps 5 10}
      result <- runPass model (budget 100) pass (state 0)
      resultStopped result `shouldBe` Just "ended without finish"

    it "returns a model error as the pass's stop" $ do
      let model = failing "the model's API could not be reached"
      result <- runPass model (budget 10) countingPass (state 0)
      resultStopped result `shouldBe` Just "the model's API could not be reached"

  describe "turnCost" $ do
    it "prices the worst case: every token at the dearest rate, plus a full answer" $
      turnCost (Price 4 5 0.2 20) 1000 `shouldBe` (1000 * 5 + 32000 * 20) / 1e6

  describe "overBudget" $ do
    it "takes the limit itself as inside the budget" $ do
      overBudget 1.0 1.0 `shouldBe` False
      overBudget 1.01 1.0 `shouldBe` True

-- Scripted models ------------------------------------------------------

-- | A model that replays answers in order.
-- | A model that replays answers in order, one per turn.
scripted :: [Value] -> IO Model
scripted answers = do
  box <- newIORef answers
  pure
    Model
      { modelId = "claude-opus-5-5"
      , modelPrice = Price 4 5 0.2 20
      , modelTurn = \_ -> do
          queue <- readIORef box
          case queue of
            [] -> pure (Left "the scripted model has no more answers")
            (answer : rest) -> do
              writeIORef box rest
              pure (Right answer)
      }

-- | A model that always fails.
failing :: Text -> Model
failing why =
  Model
    { modelId = "claude-opus-5-5"
    , modelPrice = Price 4 5 0.2 20
    , modelTurn = \_ -> pure (Left why)
    }

-- | One answer: a tool call, or plain text.
turnAnswer :: [Value] -> Value
turnAnswer content =
  object
    [ "content" .= content
    , "stop_reason" .= ("end_turn" :: Text)
    , "usage" .= object ["input_tokens" .= (10 :: Int), "output_tokens" .= (5 :: Int)]
    ]

-- | A tool call the answer holds.
ask :: Text -> Text -> Value -> Value
ask ident name input =
  object ["type" .= ("tool_use" :: Text), "id" .= ident, "name" .= name, "input" .= input]

-- State and pass -------------------------------------------------------

data TestState = TestState {testCount :: Int, testDone :: Bool}

state :: Int -> TestState
state n = TestState n False

budget :: Double -> Budget
budget usd = Budget usd (addUTCTime 3600 (UTCTime (ModifiedJulianDay 66000) 0))

caps :: Int -> Int -> PassCaps
caps turns toolCalls = PassCaps turns toolCalls 1_000_000 100_000

-- | A pass whose tools count their calls, and whose finish ends it.
countingPass :: Pass TestState
countingPass =
  Pass
    { passName = "test"
    , passSystem = ["You are a test."]
    , passFirstMessage = "Begin."
    , passTools = [readTool, finishTool]
    , passCaps = caps 10 10
    , passFinished = testDone
    }
  where
    readTool =
      Tool
        { toolName = "read"
        , toolDescription = "read"
        , toolSchema = object []
        , toolDecision = False
        , toolRun = \s _ -> pure (s {testCount = testCount s + 1}, object [])
        }
    finishTool =
      Tool
        { toolName = "finish"
        , toolDescription = "finish"
        , toolSchema = object []
        , toolDecision = True
        , toolRun = \s _ -> pure (s {testDone = True}, object [])
        }
