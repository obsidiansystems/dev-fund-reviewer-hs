-- | The tool-use loop of one model pass.
--
-- A pass is a conversation. It opens with a message of the bot. In each
-- turn the model answers, the loop runs the tool calls of the answer in
-- order, and their results go back as the next message. The pass is over
-- when a tool has finished it ('passFinished'). Otherwise it goes on
-- until a limit stops it: the pass's turns or tokens, the review's
-- deadline, the review's cost limit, or the model's context window.
--
-- Four rules protect what a pass decides:
--
-- * No turn starts that could cost more than the review has left, or that
--   could overflow the context window ('turnCost', 'limitReached').
-- * Past the tool-call cap or the deadline only decisions still run, so
--   the model can still say what it concluded.
-- * A finish does not count when a decision in the same answer was
--   refused: the pass goes on, so that the model reads the refusal.
-- * Once a limit is reached, the tools learn it from the state
--   ('passAtLimit'), so that a finish which could ask for one more look
--   ends the pass.
--
-- A test replays a scripted model, so the loop itself needs no network.
module Dfreview.Agent.Loop (runPass) where

import Control.Exception (SomeException, try)
import Control.Monad (foldM)
import Data.Aeson (Value, encode, object, toJSON, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (for_)
import Data.List (find)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Dfreview.Agent.Model (Model (..))
import Dfreview.Agent.Pass
import Dfreview.Agent.Wire
import Dfreview.Config.Limits (PassCaps (..))
import Dfreview.Config.Prices (Usage (..), costUsd)
import Dfreview.Text (failureLine)

-- | A pass under way.
data Running s = Running
  { runningState :: s
  , runningMessages :: [Value]
  -- ^ The conversation, newest first.
  , runningKnown :: Int
  -- ^ The tokens of the last request and its answer, as the API counted them.
  , runningAdded :: [Value]
  -- ^ The messages added since that answer, which no count covers yet.
  , runningUsage :: Usage
  , runningCost :: Double
  , runningTurns :: Int
  , runningCalls :: Int
  , runningNudged :: Bool
  , runningToolLimit :: Bool
  }

-- | The tool calls of one answer while they run.
data Round s = Round
  { roundState :: s
  , roundResults :: [ToolResult]
  -- ^ Newest first.
  , roundCalls :: Int
  -- ^ The tool calls the pass has run so far.
  , roundRefused :: Bool
  -- ^ A decision of this answer was refused or failed.
  , roundFinishing :: [Text]
  -- ^ The ids of the calls that finished the pass.
  , roundToolLimit :: Bool
  }

-- | Run one pass to its end.
runPass :: Model -> Budget -> Pass s -> s -> IO (PassResult s)
runPass model budget pass state0 = do
  record ["user" .= passFirstMessage pass]
  beforeTurn
    Running
      { -- a pass starts open, also from the state of a pass that finished
        runningState = passReopen pass state0
      , runningMessages = [userText (passFirstMessage pass)]
      , runningKnown = 0
      , runningAdded = []
      , runningUsage = mempty
      , runningCost = 0
      , runningTurns = 0
      , runningCalls = 0
      , runningNudged = False
      , runningToolLimit = False
      }
  where
    caps = passCaps pass

    beforeTurn r
      | passFinished pass (runningState r) = end r Nothing
      | otherwise = do
          now <- getCurrentTime
          let request = requestOf r
              -- what the API counted, and what was added since, in bytes: never fewer than its tokens
              tokens = runningKnown r + tokensAtMost (if runningTurns r == 0 then request else toJSON (runningAdded r))
          maybe (turn r request) (end r . Just) (limitReached now tokens r)

    limitReached now tokens r
      | runningTurns r >= capTurns caps = Just ("turn limit (" <> shown (capTurns caps) <> ")")
      | inputUsed (runningUsage r) >= capInputTokens caps || usageOutput (runningUsage r) >= capOutputTokens caps = Just "token limit"
      | now > budgetDeadline budget = Just "time limit"
      | overBudget (runningCost r + dearestTurn tokens) (budgetUsd budget) = Just "cost limit"
      | tokens + modelMaxOutput model > modelWindow model = Just "context limit"
      | otherwise = Nothing

    -- The most a turn of this model can cost whose request has this many
    -- tokens at most.
    dearestTurn = turnCost (modelPrice model) (modelMaxOutput model)

    requestOf r =
      turnRequest
        Turn
          { turnModel = modelId model
          , turnMaxOutput = modelMaxOutput model
          , turnEffort = passEffort pass
          , turnSystem = passSystem pass
          , turnTools = [object ["name" .= toolName t, "description" .= toolDescription t, "input_schema" .= toolSchema t] | t <- passTools pass]
          , turnMessages = reverse (runningMessages r)
          }

    turn r request = do
      answered <- modelTurn model request
      case answered >>= parseAnswer of
        Left why -> end r (Just why)
        Right answer -> do
          let used = answerUsage answer
              r' =
                r
                  { runningUsage = runningUsage r <> used
                  , runningCost = runningCost r + costUsd (modelPrice model) used
                  , runningTurns = runningTurns r + 1
                  , runningMessages = assistantEcho (answerContent answer) : runningMessages r
                  , runningKnown = inputUsed used + usageOutput used
                  , runningAdded = []
                  }
          record ["turn" .= runningTurns r', "model" .= answerModel answer, "stop" .= show (answerStop answer), "tokens" .= runningKnown r', "content" .= answerContent answer]
          afterAnswer r' answer

    afterAnswer r answer
      -- the price is the asked model's, so a turn another model served cannot be charged
      | Just served <- answerModel answer, not (modelId model `T.isPrefixOf` served) = end r (Just ("the API answered with the model " <> served <> ", which has no price"))
      | otherwise = case answerStop answer of
          Declined category -> end r (Just ("the model declined" <> maybe "" (\c -> " (category " <> c <> ")") category))
          Paused -> beforeTurn r
          stop
            | null (answerCalls answer) -> nudge r
            | otherwise -> runCalls r (stop == CutOff) (answerCalls answer)

    -- An answer without a tool call is asked once to go on.
    nudge r
      | runningNudged r = end r (Just "ended without finish")
      | otherwise = do
          record ["user" .= nudgeText]
          beforeTurn r{runningNudged = True, runningMessages = userText nudgeText : runningMessages r, runningAdded = userText nudgeText : runningAdded r}

    runCalls r cut calls = do
      let cutCall = if cut then callId <$> listToMaybe (reverse calls) else Nothing
      done <- foldM (runCall r cutCall) Round{roundState = runningState r, roundResults = [], roundCalls = runningCalls r, roundRefused = False, roundFinishing = [], roundToolLimit = runningToolLimit r} calls
      let undone = roundRefused done && not (null (roundFinishing done))
          results =
            [ if undone && callId (resultCall result) `elem` roundFinishing done then result{resultValue = failure notApplied} else result
            | result <- reverse (roundResults done)
            ]
          message = toolResults results
      for_ results $ \ToolResult{resultCall = call, resultValue = value} ->
        record ["tool_use_id" .= callId call, "tool" .= callTool call, "input" .= callInput call, "result" .= value, "cut" .= isCut value]
      beforeTurn
        r
          { runningState = (if undone then passReopen pass else id) (roundState done)
          , runningCalls = roundCalls done
          , runningToolLimit = roundToolLimit done
          , runningMessages = message : runningMessages r
          , runningAdded = message : runningAdded r
          }

    runCall r cutCall done@Round{roundCalls = made} call = do
      now <- getCurrentTime
      let refused tool why = done{roundResults = ToolResult call (failure why) (left r made) : roundResults done, roundRefused = roundRefused done || maybe False toolDecision tool}
          capped = made >= capToolCalls caps
          -- the results of this answer are not all in yet, so their size is not counted
          atLimit = capped || isJust (limitReached now (runningKnown r) r)
          before = (if atLimit then passAtLimit pass else id) (roundState done)
      case find ((== callTool call) . toolName) (passTools pass) of
        -- the name as the model gave it, which the team's text may have led it to
        Nothing -> pure (refused Nothing ("no tool " <> callTool call <> " in this pass"))
        Just tool
          | Just (callId call) == cutCall -> pure (refused (Just tool) "This call was cut off at the output limit; send it again.")
          | toolDecision tool -> ran before tool
          | now > budgetDeadline budget -> pure (refused (Just tool) "Time limit reached; this call was not run.")
          | capped -> pure (refused (Just tool) (passLimitNote pass)){roundToolLimit = True}
          | otherwise -> ran before tool
      where
        ran before tool = do
          -- a tool that throws changes nothing, and the model is told what failed
          outcome <- try (toolRun tool before (callInput call))
          let (after, value) = case outcome of
                Left (err :: SomeException) -> (before, failure ("tool failed: " <> failureLine err))
                Right changed -> changed
              finishing = not (passFinished pass before) && passFinished pass after
          pure
            done
              { roundState = after
              , roundResults = ToolResult call value (left r (made + 1)) : roundResults done
              , roundCalls = made + 1
              , roundRefused = roundRefused done || (toolDecision tool && notDone value && not finishing)
              , roundFinishing = [callId call | finishing] <> roundFinishing done
              }

    -- What the pass has left after this many tool calls.
    left r calls =
      "[turns left "
        <> shown (turnsLeft r)
        <> " · tool calls left "
        <> shown (max 0 (capToolCalls caps - calls))
        <> " · input tokens left "
        <> shown (inputLeft r)
        <> "]"

    -- Each turn sends the whole conversation again, so the input tokens or
    -- the review's cost limit can end the pass well before its turns do.
    turnsLeft r = minimum [capTurns caps - runningTurns r, (inputLeft r + conversation - 1) `div` conversation, paidFor r]
      where
        conversation = max 1 (runningKnown r)

    -- The turns the review's cost limit pays for after the next one. The
    -- next one is not counted, since whether the loop starts it depends on
    -- the size of the results it sends, which are not all in yet. What it
    -- can cost at most without them is set aside. Each of the others is
    -- taken to read the conversation as it is now from the cache, and to
    -- cost for the rest what a turn of this pass has cost on average.
    -- While no turn has cost anything there is nothing to divide by, and
    -- the other two limits decide.
    paidFor r
      | runningCost r <= 0 = maxBound
      | otherwise = floor (max 0 spare / perTurn)
      where
        spare = budgetUsd budget - runningCost r - dearestTurn (runningKnown r)
        perTurn = cacheRead (runningKnown r) + (runningCost r - cacheRead (usageCacheRead (runningUsage r))) / fromIntegral (runningTurns r)
        cacheRead tokens = costUsd (modelPrice model) mempty{usageCacheRead = tokens}

    inputLeft r = max 0 (capInputTokens caps - inputUsed (runningUsage r))

    end r stopped = do
      record ["stopped" .= stopped, "usd" .= runningCost r]
      pure
        PassResult
          { resultState = runningState r
          , resultUsage = runningUsage r
          , resultCostUsd = runningCost r
          , resultTurns = runningTurns r
          , resultStopped = stopped
          , resultToolLimit = runningToolLimit r
          }

    record :: [Pair] -> IO ()
    record members = for_ (passTranscript pass) $ \path ->
      BL.appendFile path (encode (object (("pass" .= passName pass) : members)) <> "\n")

inputUsed :: Usage -> Int
inputUsed usage = usageInput usage + usageCacheRead usage + usageCacheWrite usage

shown :: Int -> Text
shown = T.pack . show

nudgeText :: Text
nudgeText = "Continue with the tools. Call finish when this pass is done."

-- | What a finish is answered with when a decision in the same answer was
-- refused or failed.
notApplied :: Text
notApplied = "finish was not applied: a call in this answer was refused or failed; read it, fix it or leave it out, then call finish again"
