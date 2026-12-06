-- | The tool-use loop of the Anthropic Messages API. Each turn sends the
-- instructions, the tools and the messages so far, reads the answer's
-- content blocks, runs each tool call in order and answers with one user
-- message of tool results, until the pass finishes or a limit stops it.
-- A test replays a scripted model, so the loop itself needs no network.
module Dfreview.Agent.Loop
  ( Model (..)
  , modelFromEnv
  , Tool (..)
  , Pass (..)
  , Budget (..)
  , PassResult (..)
  , runPass
  , turnCost
  , overBudget
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, try)
import Control.Monad (foldM)
import Data.Aeson (FromJSON (..), Value (..), eitherDecode', encode, object, toJSONList, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString.Lazy qualified as BL
import Data.List (find)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Config (Limits (..), ModelLimits (..), PassCaps (..), Price (..), Root, Usage (..), costUsd, loadPrice)
import Network.HTTP.Client qualified as Client
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import System.Environment (lookupEnv)

-- | A model that answers one turn. Tests give one that replays scripted answers.
data Model = Model
  { modelId :: Text
  , modelPrice :: Price
  , modelTurn :: Value -> IO (Either Text Value)
  -- ^ A Messages API request body to its response body.
  }

-- | The model of @config/limits.json@ with the credentials of the environment, or why no model is called.
modelFromEnv :: Root -> Limits -> IO (Either Text Model)
modelFromEnv root limits = do
  agent <- lookupEnv "DFREVIEW_AGENT"
  key <- lookupEnv "ANTHROPIC_API_KEY"
  let name = modelName (limitsModel limits)
  case agent of
    Just "off" -> pure (Left "the model is switched off")
    _ -> case key of
      Nothing -> pure (Left "no model credentials")
      Just secret -> do
        priced <- try (loadPrice root name)
        case priced of
          Left (why :: SomeException) -> pure (Left ("the model has no price, so it is never called: " <> T.pack (show why)))
          Right price -> do
            manager <- newTlsManagerWith tlsManagerSettings{Client.managerResponseTimeout = Client.responseTimeoutMicro 600_000_000}
            pure (Right (anthropicModel manager secret name price))

-- | A model that POSTs the Messages API, with a ten-minute timeout. An
-- answer of 429 or 5xx is asked for again after 2, 4 and 8 seconds.
anthropicModel :: Client.Manager -> String -> Text -> Price -> Model
anthropicModel manager secret name price = Model{modelId = name, modelPrice = price, modelTurn = post [2, 4, 8] . encode}
  where
    post :: [Int] -> BL.ByteString -> IO (Either Text Value)
    post waits body = do
      outcome <- try (Client.httpLbs (request body) manager)
      case outcome of
        -- only the kind of failure is shown: the request holds the key
        Left (Client.HttpExceptionRequest _ why) -> pure (Left ("the model's API could not be reached: " <> T.pack (takeWhile (/= '\n') (show why))))
        Left (Client.InvalidUrlException _ why) -> pure (Left (T.pack why))
        Right response -> answered waits body (statusCode (Client.responseStatus response)) (Client.responseBody response)

    answered waits body code bytes
      | code == 429 || code >= 500 = case waits of
          seconds : later -> threadDelay (seconds * 1_000_000) >> post later body
          [] -> pure (Left ("the model's API answered " <> T.pack (show code) <> ", also after the retries"))
      | code >= 200 && code < 300 = pure (either (Left . ("the model's answer is not JSON: " <>) . T.pack) Right (eitherDecode' bytes))
      | otherwise = pure (Left ("the model's API answered " <> T.pack (show code) <> ": " <> T.take 200 (TE.decodeUtf8Lenient (BL.toStrict bytes))))

    request body =
      (Client.parseRequest_ "https://api.anthropic.com/v1/messages")
        { Client.method = "POST"
        , Client.requestHeaders =
            [ ("content-type", "application/json")
            , ("x-api-key", TE.encodeUtf8 (T.pack secret))
            , ("anthropic-version", "2023-06-01")
            ]
        , Client.requestBody = Client.RequestBodyLBS body
        }

-- | A tool as the API reads it.
toolJson :: Tool s -> Value
toolJson tool =
  object
    [ "name" .= toolName tool
    , "description" .= toolDescription tool
    , "input_schema" .= toolSchema tool
    ]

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

-- | The most a turn with this many input tokens can cost: every token at the dearest rate, plus a full answer.
turnCost :: Price -> Int -> Double
turnCost price inputTokens =
  ( fromIntegral inputTokens * maximum [priceInput price, priceCacheWrite price, priceCacheRead price]
      + fromIntegral maxTurnOutput * priceOutput price
  )
    / 1e6

-- | Whether what is spent is past what is allowed.
overBudget :: Double -> Double -> Bool
overBudget spent limit = spent > limit

-- | The longest answer a turn can have, so also the most its output can cost.
maxTurnOutput :: Int
maxTurnOutput = 32_000

-- The loop -------------------------------------------------------------

-- | One content block of an answer that the loop reads.
data Block = Say Text | Ask Text Text Value

instance FromJSON Block where
  parseJSON = withObject "content block" $ \o -> do
    kind <- o .: "type" :: Parser Text
    case kind of
      "text" -> Say <$> o .: "text"
      "tool_use" -> Ask <$> o .: "id" <*> o .: "name" <*> o .: "input"
      _ -> fail "a block the loop does not read"

-- | One answer: its blocks, why it stopped and the tokens it used.
data Answer = Answer {answerBlocks :: [Block], answerStop :: Maybe Text, answerUsage :: Usage}

data Raw = Raw {rawContent :: [Value], rawStop :: Maybe Text, rawTokens :: Maybe RawTokens}

parseBody :: Value -> Parser Raw
parseBody = withObject "answer" $ \o ->
  Raw <$> o .:? "content" .!= [] <*> o .:? "stop_reason" <*> o .:? "usage"

parseAnswer :: Value -> Either Text Answer
parseAnswer body = case parseEither parseBody body of
  Left why -> Left ("the answer could not be read: " <> T.pack why)
  Right raw ->
    Right
      Answer
        { answerBlocks = mapMaybe (either (const Nothing) Just . parseEither parseJSON) (rawContent raw)
        , answerStop = rawStop raw
        , answerUsage = rawUsageOf (rawTokens raw)
        }

data RawTokens = RawTokens
  { rawInput :: Int
  , rawWrite :: Int
  , rawRead :: Int
  , rawOutput :: Int
  }

instance FromJSON RawTokens where
  parseJSON = withObject "usage" $ \o -> do
    input <- o .:? "input_tokens" .!= 0
    cacheWrite <- o .:? "cache_creation_input_tokens" .!= 0
    cacheRead <- o .:? "cache_read_input_tokens" .!= 0
    output <- o .:? "output_tokens" .!= 0
    pure RawTokens{rawInput = input, rawWrite = cacheWrite, rawRead = cacheRead, rawOutput = output}

rawUsageOf :: Maybe RawTokens -> Usage
rawUsageOf = maybe mempty (\t -> Usage{usageInput = rawInput t, usageCacheWrite = rawWrite t, usageCacheRead = rawRead t, usageOutput = rawOutput t})

-- | One tool call of an answer.
data Call = Call
  { callId :: Text
  , callTool :: Text
  , callInput :: Value
  }

data Running s = Running
  { runningState :: s
  , runningMessages :: [Value]
  , runningUsage :: Usage
  , runningCost :: Double
  , runningTurns :: Int
  , runningCalls :: Int
  , runningNudged :: Bool
  }

-- | Run one pass: turn after turn until the model calls a finishing tool,
-- the pass's limits stop it, or the model fails.
runPass :: Model -> Budget -> Pass s -> s -> IO (PassResult s)
runPass model budget pass state0 =
  step
    Running
      { runningState = state0
      , runningMessages = [first]
      , runningUsage = mempty
      , runningCost = 0
      , runningTurns = 0
      , runningCalls = 0
      , runningNudged = False
      }
  where
    caps = passCaps pass
    first = object ["role" .= ("user" :: Text), "content" .= passFirstMessage pass]

    inputUsed usage = usageInput usage + usageCacheRead usage + usageCacheWrite usage

    done r stopped =
      pure
        PassResult
          { resultState = runningState r
          , resultUsage = runningUsage r
          , resultCostUsd = runningCost r
          , resultTurns = runningTurns r
          , resultStopped = stopped
          }

    step r
      | passFinished pass (runningState r) = done r Nothing
      | runningTurns r >= capTurns caps =
          done r (Just ("turn limit (" <> T.pack (show (capTurns caps)) <> ")"))
      | inputUsed (runningUsage r) >= capInputTokens caps || usageOutput (runningUsage r) >= capOutputTokens caps =
          done r (Just "token limit")
      | otherwise = do
          now <- getCurrentTime
          if now > budgetDeadline budget
            then done r (Just "time limit")
            else do
              let request =
                    object
                      [ "model" .= modelId model
                      , "max_tokens" .= maxTurnOutput
                      , "system" .= systemBlocks
                      , "tools" .= map toolJson (passTools pass)
                      , "messages" .= reverse (runningMessages r)
                      ]
                  estimate = fromIntegral (BL.length (encode request)) :: Int
              if overBudget (runningCost r + turnCost (modelPrice model) estimate) (budgetUsd budget)
                then done r (Just "cost limit")
                else turn r request

    systemBlocks =
      [ block
      | (n, text) <- zip [1 :: Int ..] (passSystem pass)
      , let block =
              object
                ( ["type" .= ("text" :: Text), "text" .= text]
                    <> ["cache_control" .= object ["type" .= ("ephemeral" :: Text)] | n == length (passSystem pass)]
                )
      ]

    turn r request = do
      answer <- modelTurn model request
      case parseAnswer =<< answer of
        Left why -> done r (Just why)
        Right got ->
          let u = answerUsage got
              r' =
                r
                  { runningUsage = runningUsage r <> u
                  , runningCost = runningCost r + costUsd (modelPrice model) u
                  , runningTurns = runningTurns r + 1
                  , runningMessages =
                      object ["role" .= ("assistant" :: Text), "content" .= blocksValue got] : runningMessages r
                  }
           in case answerStop got of
                Just "refusal" -> done r' (Just "the model declined")
                _ -> case [Call{callId = i, callTool = n, callInput = v} | Ask i n v <- answerBlocks got] of
                  [] -> nudge r'
                  calls -> runCalls r' calls

    blocksValue answer = toJSONList (map blockValue (answerBlocks answer))

    blockValue = \case
      Say text -> object ["type" .= ("text" :: Text), "text" .= text]
      Ask ident name input ->
        object ["type" .= ("tool_use" :: Text), "id" .= ident, "name" .= name, "input" .= input]

    nudge r
      | runningNudged r = done r (Just "ended without finish")
      | otherwise =
          step
            r
              { runningNudged = True
              , runningMessages =
                  object ["role" .= ("user" :: Text), "content" .= nudgeText] : runningMessages r
              }

    nudgeText :: Text
    nudgeText = "Continue with the tools. Call finish when this pass is done."

    -- Run the calls of one answer in order. Past the tool-call cap or the
    -- deadline only decisions still run, and the pass ends with this answer.
    runCalls r calls = do
      now <- getCurrentTime
      let limit
            | now > budgetDeadline budget = Just "time limit"
            | runningCalls r + length calls > capToolCalls caps =
                Just ("tool call limit (" <> T.pack (show (capToolCalls caps)) <> ")")
            | otherwise = Nothing
      (state, results) <- foldM (runCall (isJust limit)) (runningState r, []) calls
      let r' =
            r
              { runningState = state
              , runningCalls = runningCalls r + length calls
              , runningMessages = object ["role" .= ("user" :: Text), "content" .= reverse results] : runningMessages r
              }
      case limit of
        Just why | not (passFinished pass state) -> done r' (Just why)
        _ -> step r'

    runCall limited (state, results) (Call ident name input) = case knownTool name of
      Nothing -> pure (state, resultBlock ident (failure ("no tool " <> name <> " in this pass")) : results)
      Just tool
        | limited && not (toolDecision tool) ->
            pure (state, resultBlock ident (failure "limit reached; this call was not run") : results)
        | otherwise -> do
            (next, answer) <- runOne state tool input
            pure (next, resultBlock ident answer : results)

    failure :: Text -> Value
    failure why = object ["error" .= why]

    -- A tool that throws changes nothing, and the model is told what failed.
    runOne state tool input = do
      outcome <- try (toolRun tool state input)
      pure $ case outcome of
        Left (err :: SomeException) -> (state, failure ("tool failed: " <> T.pack (takeWhile (/= '\n') (show err))))
        Right changed -> changed

    resultBlock ident value =
      object
        [ "type" .= ("tool_result" :: Text)
        , "tool_use_id" .= ident
        , "content" .= T.unpack (TE.decodeUtf8 (BL.toStrict (encode value)))
        ]

    knownTool name = find ((== name) . toolName) (passTools pass)
