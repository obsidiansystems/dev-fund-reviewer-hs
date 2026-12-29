-- | The JSON of Anthropic's Messages API, as far as the loop sends and
-- reads it: the request of one turn, the messages that go into it, and
-- the tool calls, the stop reason and the token counts of an answer.
-- Everything here is pure.
--
-- An answer's content goes back to the API exactly as it came
-- ('assistantEcho'). The API requires this of the thinking blocks of an
-- answer that calls tools, and the loop has no reason to rewrite the rest.
module Dfreview.Agent.Wire
  ( -- * A request
    Turn (..)
  , turnRequest
  , userText
  , assistantEcho
  , ToolResult (..)
  , toolResults
  , toolText
  , isCut
  , jsonText
  , failure
  , refusal
  , isFailure
  , notDone
  , tokensAtMost

    -- * An answer
  , Answer (..)
  , Stop (..)
  , Call (..)
  , parseAnswer
  ) where

import Data.Aeson (ToJSON, Value (..), encode, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Config.Prices (Usage (..))

-- A request -------------------------------------------------------------

-- | What one request is made of.
data Turn = Turn
  { turnModel :: Text
  , turnMaxOutput :: Int
  -- ^ The longest answer the model may give, in tokens.
  , turnEffort :: Text
  -- ^ How hard the model should think: @low@, @medium@, @high@, @xhigh@ or @max@.
  , turnSystem :: [Text]
  -- ^ The instructions, in blocks. They are the same for every turn of a pass.
  , turnTools :: [Value]
  , turnMessages :: [Value]
  -- ^ The conversation so far, oldest first.
  }

-- | The body of a request.
--
-- The model thinks as much as the effort allows, and its thinking comes
-- back summarised, so a transcript shows it. Two cache marks keep the
-- cost of a long pass down: one after the instructions, which no turn
-- changes, and one for the request as a whole, so that each turn reads
-- the conversation up to the turn before it from the cache.
turnRequest :: Turn -> Value
turnRequest turn =
  object
    [ "model" .= turnModel turn
    , "max_tokens" .= turnMaxOutput turn
    , "system" .= systemBlocks (turnSystem turn)
    , "tools" .= turnTools turn
    , "messages" .= turnMessages turn
    , "thinking" .= object ["type" .= ("adaptive" :: Text), "display" .= ("summarized" :: Text)]
    , "output_config" .= object ["effort" .= turnEffort turn]
    , "cache_control" .= ephemeral
    ]

-- | The instructions as text blocks, with a cache mark on the last.
systemBlocks :: [Text] -> [Value]
systemBlocks texts =
  [ object (["type" .= ("text" :: Text), "text" .= text] <> ["cache_control" .= ephemeral | n == length texts])
  | (n, text) <- zip [1 ..] texts
  ]

-- | A cache entry that lives five minutes, the kind @config/prices.json@
-- prices as a cache write.
ephemeral :: Value
ephemeral = object ["type" .= ("ephemeral" :: Text)]

-- | A message of the bot's own words.
userText :: Text -> Value
userText text = object ["role" .= ("user" :: Text), "content" .= text]

-- | An answer's content as the message that goes back, unchanged.
assistantEcho :: [Value] -> Value
assistantEcho content = object ["role" .= ("assistant" :: Text), "content" .= content]

-- | What a tool answered to one call.
data ToolResult = ToolResult
  { resultCall :: Call
  , resultValue :: Value
  , resultLeft :: Text
  -- ^ A line for the model on what the pass has left, so that it can pace itself.
  }

-- | The message that answers the tool calls of one answer, in their order.
-- Each result is two texts, the tool's answer as 'toolText' gives it and
-- the line on what is left. A result that is a 'failure' is marked as an error.
toolResults :: [ToolResult] -> Value
toolResults results = object ["role" .= ("user" :: Text), "content" .= map block results]
  where
    block result =
      object
        ( [ "type" .= ("tool_result" :: Text)
          , "tool_use_id" .= callId (resultCall result)
          , "content" .= [text (toolText (resultCall result) (resultValue result)), text (resultLeft result)]
          ]
            <> ["is_error" .= True | isFailure (resultValue result)]
        )
    text :: Text -> Value
    text words' = object ["type" .= ("text" :: Text), "text" .= words']

-- | The text the model reads of a tool's answer to a call, which is its
-- JSON, cut at 200,000 characters. A cut closes a data block it left open
-- and adds a line that says so and, when the call takes a field that asks for
-- less ('narrowingFields'), asks the model to narrow its request.
toolText :: Call -> Value -> Text
toolText call value
  | T.null rest = shown
  | otherwise = shown <> closing <> "\n[The answer was cut here." <> narrow <> "]"
  where
    (shown, rest) = splitAnswer value
    -- No data block's text holds a data tag, so the block of the last
    -- opening tag is open when no closing tag follows it. In JSON the line
    -- break before a closing tag is escaped.
    (opened, after) = T.breakOnEnd "<data" shown
    closing = if T.null opened || "</data>" `T.isInfixOf` after then "" else "\\n</data>"
    narrow = if any (`hasMember` callInput call) narrowingFields then " Narrow the request." else ""

-- | The input fields that ask for less: read_file and read_run_log take a
-- range, list_files a prefix, search_code words and list_changes the version
-- to start from. The other tools take nothing that asks for less.
narrowingFields :: [KeyMap.Key]
narrowingFields = ["start_line", "prefix", "words", "from"]

-- | Whether 'toolText' cuts a tool's answer.
isCut :: Value -> Bool
isCut = not . T.null . snd . splitAnswer

-- | The most characters of an answer the model reads: room for a whole
-- proposal or delivery report, which it cannot read in parts.
answerLimit :: Int
answerLimit = 200_000

-- | A tool's answer as JSON, split where 'toolText' cuts it.
splitAnswer :: Value -> (Text, Text)
splitAnswer = T.splitAt answerLimit . jsonText

-- | A value's JSON as text.
jsonText :: ToJSON a => a -> Text
jsonText = TE.decodeUtf8Lenient . BL.toStrict . encode

-- | What a tool answers when it could not do what was asked.
failure :: Text -> Value
failure why = object ["error" .= why]

-- | What a tool answers when code does not accept the call, with the
-- sentence that says why.
refusal :: Text -> Value
refusal why = object ["refused" .= why]

-- | Whether a tool's answer is a 'failure': an object with an @error@
-- member.
isFailure :: Value -> Bool
isFailure = hasMember "error"

-- | Whether a tool's answer says that the call changed nothing: a
-- 'failure' or a 'refusal'.
notDone :: Value -> Bool
notDone value = isFailure value || hasMember "refused" value

hasMember :: KeyMap.Key -> Value -> Bool
hasMember name = \case
  Object members -> KeyMap.member name members
  _ -> False

-- | An upper bound on the tokens of a piece of JSON: its bytes, since
-- every token is at least one byte. Half the characters would be no
-- bound: Chinese or Korean text can have a token for each character.
tokensAtMost :: Value -> Int
tokensAtMost = fromIntegral . BL.length . encode

-- An answer -------------------------------------------------------------

-- | One answer of the model.
data Answer = Answer
  { answerContent :: [Value]
  -- ^ The content blocks as they came.
  , answerCalls :: [Call]
  , answerStop :: Stop
  , answerUsage :: Usage
  , answerModel :: Maybe Text
  -- ^ The model that served the turn, as the API names it.
  }

-- | Why an answer ended, as far as the loop acts on it.
data Stop
  = -- | The model was done, or wants its tool calls answered.
    Ended
  | -- | The answer reached the output limit or the context window, so its
    -- last tool call may be cut short.
    CutOff
  | -- | The API paused a long turn; the same conversation continues it.
    Paused
  | -- | The API declined to answer, with the category it names, if any.
    Declined (Maybe Text)
  deriving stock (Eq, Show)

-- | One tool call of an answer.
data Call = Call
  { callId :: Text
  , callTool :: Text
  , callInput :: Value
  }
  deriving stock (Eq, Show)

-- | Read an answer. A tool call without an id or a name fails the whole
-- answer, since the loop could not answer it.
parseAnswer :: Value -> Either Text Answer
parseAnswer = first (("the answer could not be read: " <>) . T.pack) . parseEither answer
  where
    answer = withObject "answer" $ \o -> do
      content <- o .:? "content" .!= []
      calls <- catMaybes <$> traverse call content
      reason <- o .:? "stop_reason"
      details <- o .:? "stop_details"
      category <- maybe (pure Nothing) (withObject "stop details" (.:? "category")) details
      usage <- maybe (pure mempty) tokens =<< o .:? "usage"
      model <- o .:? "model"
      pure
        Answer
          { answerContent = content
          , answerCalls = calls
          , answerStop = stopOf reason category
          , answerUsage = usage
          , answerModel = model
          }

    call :: Value -> Parser (Maybe Call)
    call = withObject "content block" $ \o -> do
      kind <- o .: "type"
      if kind == ("tool_use" :: Text)
        then Just <$> (Call <$> o .: "id" <*> o .: "name" <*> o .:? "input" .!= Null)
        else pure Nothing

    tokens = withObject "usage" $ \o -> do
      input <- o .:? "input_tokens" .!= 0
      cacheWrite <- o .:? "cache_creation_input_tokens" .!= 0
      cacheRead <- o .:? "cache_read_input_tokens" .!= 0
      output <- o .:? "output_tokens" .!= 0
      pure Usage{usageInput = input, usageCacheWrite = cacheWrite, usageCacheRead = cacheRead, usageOutput = output}

-- | The stop reasons of the API, as the loop tells them apart.
stopOf :: Maybe Text -> Maybe Text -> Stop
stopOf reason category = case reason of
  Just "max_tokens" -> CutOff
  Just "model_context_window_exceeded" -> CutOff
  Just "pause_turn" -> Paused
  Just "refusal" -> Declined category
  _ -> Ended
