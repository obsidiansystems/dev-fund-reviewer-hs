-- | A scripted model for the specs of the tool-use loop and of the
-- passes, with the answers, the budget and the limits they use.
module Dfreview.Agent.TestModel
  ( scripted
  , answer
  , answerWith
  , usage
  , ask
  , said
  , budget
  , caps
  ) where

import Data.Aeson (ToJSON, Value, encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text.Encoding qualified as TE
import Data.Time (Day (..), UTCTime (..), addUTCTime)
import Dfreview.Agent.Model (Model (..))
import Dfreview.Agent.Pass (Budget (..))
import Dfreview.Config.Limits (PassCaps (..))
import Dfreview.Config.Prices (Price (..))

-- | A model that replays answers in order, one per turn, and the requests
-- it was sent so far, oldest first.
scripted :: [Value] -> IO (Model, IO [Value])
scripted answers = do
  queue <- newIORef answers
  seen <- newIORef []
  let turn request = do
        modifyIORef' seen (request :)
        left <- readIORef queue
        case left of
          [] -> pure (Left "the scripted model has no more answers")
          next : rest -> writeIORef queue rest >> pure (Right next)
  pure
    ( Model
        { modelId = "claude-opus-5-5"
        , modelPrice = Price 4 5 0.2 20
        , modelMaxOutput = 32_000
        , modelWindow = 1_000_000
        , modelTurn = turn
        }
    , reverse <$> readIORef seen
    )

-- | An answer that ended by itself, with these content blocks.
answer :: [Value] -> Value
answer = answerWith "end_turn" usage

-- | An answer that stopped for this reason, and what the API counted of
-- its tokens.
answerWith :: Text -> Value -> [Value] -> Value
answerWith stop tokens content = object ["content" .= content, "stop_reason" .= stop, "usage" .= tokens]

-- | The count of the tokens of a short answer.
usage :: Value
usage = object ["input_tokens" .= (10 :: Int), "output_tokens" .= (5 :: Int)]

-- | A tool call, as an answer holds it.
ask :: Text -> Text -> Value
ask ident name = object ["type" .= ("tool_use" :: Text), "id" .= ident, "name" .= name, "input" .= object []]

-- | The text of a value's JSON.
said :: ToJSON value => value -> Text
said = TE.decodeUtf8Lenient . BL.toStrict . encode

-- | A budget of so many US dollars, with a deadline that is far away.
budget :: Double -> Budget
budget usd = Budget{budgetUsd = usd, budgetDeadline = addUTCTime 3600 (UTCTime (ModifiedJulianDay 66000) 0)}

-- | The limits of a pass, with so many turns and tool calls.
caps :: Int -> Int -> PassCaps
caps turns toolCalls = PassCaps{capTurns = turns, capToolCalls = toolCalls, capInputTokens = 1_000_000, capOutputTokens = 100_000}
