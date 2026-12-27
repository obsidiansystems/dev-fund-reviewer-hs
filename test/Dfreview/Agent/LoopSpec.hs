-- | What a consumer notices of the tool-use loop, on a scripted model:
-- how a pass threads state, what the model is sent, when the limits stop
-- the pass, when its tools are told of one, and what the model is told when
-- a call is not run.
module Dfreview.Agent.LoopSpec (spec) where

import Control.Exception (throwIO)
import Control.Monad (forM_)
import Data.Aeson (Key, Value (..), decode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Loop (runPass)
import Dfreview.Agent.Model (Model (..))
import Dfreview.Agent.Pass
import Dfreview.Agent.TestModel (answer, answerWith, ask, budget, caps, said, scripted, usage)
import Dfreview.Agent.Wire (failure)
import Dfreview.Config.Limits (PassCaps (..))
import Dfreview.Config.Prices (Price (..))
import Network.HTTP.Client qualified as Client
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = do
  describe "runPass" $ do
    it "threads the state through the tool call and the finish" $ do
      (model, _) <- scripted [answer [ask "t1" "read"], answer [ask "t2" "finish"]]
      result <- runPass model (budget 10) countingPass start
      testCount (resultState result) `shouldBe` 1
      testDone (resultState result) `shouldBe` True
      resultTurns result `shouldBe` 2
      resultStopped result `shouldBe` Nothing

    it "takes its own turns when it starts from the state of a pass that finished" $ do
      (model, _) <- scripted [answer [ask "t1" "read"], answer [ask "t2" "finish"]]
      result <- runPass model (budget 10) countingPass start{testDone = True}
      testCount (resultState result) `shouldBe` 1
      resultTurns result `shouldBe` 2

    it "sends an answer's content back exactly as it came, thinking included" $ do
      let thinking = object ["type" .= ("thinking" :: Text), "thinking" .= ("Let me read." :: Text), "signature" .= ("sig" :: Text)]
          content = [thinking, ask "t1" "read"]
      (model, requests) <- scripted [answer content, answer [ask "t2" "finish"]]
      _ <- runPass model (budget 10) countingPass start
      sent <- requests
      map (take 2 . messagesOf) sent
        `shouldBe` [ [userSays "Begin."]
                   , [userSays "Begin.", object ["role" .= ("assistant" :: Text), "content" .= content]]
                   ]

    it "answers each tool call with the tool's JSON and a line on what the pass has left" $ do
      (model, requests) <- scripted [answer [ask "t1" "read", ask "t2" "read"], answer [ask "t3" "finish"]]
      _ <- runPass model (budget 10) countingPass start
      sent <- requests
      map (resultsIn . last . messagesOf) (drop 1 sent) `shouldBe` [[("t1", said (object []), False), ("t2", said (object []), False)]]
      map (leftIn . last . messagesOf) (drop 1 sent)
        `shouldBe` [
                     [ "[turns left 9 · tool calls left 9 · input tokens left 999990]"
                     , "[turns left 9 · tool calls left 8 · input tokens left 999990]"
                     ]
                   ]

    it "sends the model a long answer cut, and keeps it whole in the transcript, which marks it as cut" $
      withSystemTempDirectory "dfreview-loop" $ \dir -> do
        let long = object ["text" .= T.replicate 300_000 "x"]
            readsLong tool = if toolName tool == "read" then tool{toolRun = \s _ -> pure (s, long)} else tool
            transcript = dir </> "test.transcript.jsonl"
        (model, requests) <- scripted [answer [ask "t1" "read"], answer [ask "t2" "finish"]]
        _ <- runPass model (budget 10) countingPass{passTools = map readsLong (passTools countingPass), passTranscript = Just transcript} start
        sent <- requests
        map (resultsIn . last . messagesOf) (drop 1 sent) `shouldBe` [[("t1", T.take 200_000 (said long) <> "\n[The answer was cut here.]", False)]]
        written <- BLC.lines <$> BL.readFile transcript
        [(member "result" line, member "cut" line) | Just line <- map decode written, member "tool" line /= Null]
          `shouldBe` [(long, Bool True), (object [], Bool False)]

    it "counts as turns left only those the input tokens still pay for, the last one in part" $
      -- The conversation has 15 tokens after the first turn. Three turns
      -- that send it again leave one of the 46, so a fourth still starts.
      linesLeft (budget 10) countingPass{passCaps = (caps 10 10){capInputTokens = 56}} [answer [ask "t1" "read"], answer [ask "t2" "finish"]]
        `shouldReturn` [["[turns left 4 · tool calls left 9 · input tokens left 46]"]]

    it "counts as turns left only those the cost limit still pays for after the next one" $ do
      -- The first turn sends 100,000 tokens and costs USD 0.40. The second
      -- reads them from the cache and costs 0.02. After either, the next
      -- turn can cost 1.14 at most, so of USD 3.15 there is first 1.61 and
      -- then 1.59 for the turns after it. Each of those is counted as a
      -- cache read of 0.02 and what a turn has cost on average without its
      -- cache reads, first 0.40 and then 0.20.
      let again = object ["input_tokens" .= (10 :: Int), "cache_read_input_tokens" .= (100_000 :: Int), "output_tokens" .= (5 :: Int)]
      linesLeft (budget 3.15) countingPass [answerWith "end_turn" bigUsage [ask "t1" "read"], answerWith "end_turn" again [ask "t2" "read"], answer [ask "t3" "finish"]]
        `shouldReturn` [ ["[turns left 3 · tool calls left 9 · input tokens left 900000]"]
                       , ["[turns left 7 · tool calls left 8 · input tokens left 799990]"]
                       ]

    it "counts the turns left by their cap after an answer whose tokens the API did not count" $
      linesLeft (budget 10) countingPass [answerWith "end_turn" (object []) [ask "t1" "read"], answer [ask "t2" "finish"]]
        `shouldReturn` [["[turns left 9 · tool calls left 9 · input tokens left 1000000]"]]

    it "asks for thinking, an effort, and a cache of the conversation" $ do
      (model, requests) <- scripted [answer [ask "t1" "finish"]]
      _ <- runPass model (budget 10) countingPass start
      sent <- requests
      map (member "thinking") sent `shouldBe` [object ["type" .= ("adaptive" :: Text), "display" .= ("summarized" :: Text)]]
      map (member "output_config") sent `shouldBe` [object ["effort" .= ("high" :: Text)]]
      map (member "cache_control") sent `shouldBe` [object ["type" .= ("ephemeral" :: Text)]]
      map (member "max_tokens") sent `shouldBe` [Number 32000]

    it "stops at the turn cap" $ do
      (model, _) <- scripted (repeat (answer [ask "t1" "read"]))
      result <- runPass model (budget 100) countingPass{passCaps = caps 2 10} start
      resultStopped result `shouldBe` Just "turn limit (2)"

    it "starts no turn that the budget could not pay" $ do
      (model, requests) <- scripted [answer [ask "t1" "finish"]]
      result <- runPass model (budget 0) countingPass start
      resultStopped result `shouldBe` Just "cost limit"
      requests >>= (`shouldBe` [])

    it "prices a later turn from the tokens the API counted, not from the bytes of the whole request" $ do
      -- 400,000 bytes of instructions that the API counts as 100,000
      -- tokens. The first turn may cost USD 2.64 at most. The second may
      -- cost 1.14 by the API's count, and would cost 2.64 again by bytes.
      let pass = countingPass{passSystem = [T.replicate 400_000 "x"]}
      (model, _) <- scripted [answerWith "end_turn" bigUsage [ask "t1" "read"], answerWith "end_turn" bigUsage [ask "t2" "finish"]]
      result <- runPass model (budget 3) pass start
      resultStopped result `shouldBe` Nothing
      resultTurns result `shouldBe` 2

    it "starts no turn that could overflow the context window" $ do
      (model, requests) <- scripted [answer [ask "t1" "finish"]]
      result <- runPass model{modelWindow = 32_100} (budget 10) countingPass start
      resultStopped result `shouldBe` Just "context limit"
      requests >>= (`shouldBe` [])

    it "nudges once after an answer with no tool call, then stops" $ do
      (model, requests) <- scripted (repeat (answer []))
      result <- runPass model (budget 100) countingPass start
      resultStopped result `shouldBe` Just "ended without finish"
      sent <- requests
      map (length . messagesOf) sent `shouldBe` [1, 3]

    it "continues a paused turn without a message of its own" $ do
      (model, requests) <- scripted [answerWith "pause_turn" usage [], answer [ask "t1" "finish"]]
      result <- runPass model (budget 10) countingPass start
      resultStopped result `shouldBe` Nothing
      sent <- requests
      map (length . messagesOf) sent `shouldBe` [1, 2]

    it "does not run the last call of an answer that was cut off" $ do
      (model, requests) <- scripted [answerWith "max_tokens" usage [ask "t1" "read", ask "t2" "read"], answer [ask "t3" "finish"]]
      result <- runPass model (budget 10) countingPass start
      testCount (resultState result) `shouldBe` 1
      sent <- requests
      map (resultsIn . last . messagesOf) (drop 1 sent)
        `shouldBe` [[("t1", said (object []), False), ("t2", said (failure "This call was cut off at the output limit; send it again."), True)]]

    it "refuses reads past the tool-call cap with the pass's note, and lets the model still decide" $ do
      (model, requests) <- scripted [answer [ask "t1" "read", ask "t2" "read"], answer [ask "t3" "finish"]]
      result <- runPass model (budget 10) countingPass{passCaps = caps 10 1} start
      testCount (resultState result) `shouldBe` 1
      resultStopped result `shouldBe` Nothing
      resultToolLimit result `shouldBe` True
      testDone (resultState result) `shouldBe` True
      sent <- requests
      map (resultsIn . last . messagesOf) (drop 1 sent) `shouldBe` [[("t1", said (object []), False), ("t2", said (failure "Decide now."), True)]]

    it "tells the tools of a limit in the pass's last turn, after its last tool call, once its input tokens are used and once the conversation leaves no room for another turn, and of none before" $
      forM_ [(caps 2 2, usage, False), (caps 1 2, usage, True), (caps 2 1, usage, True), ((caps 2 2){capInputTokens = 10}, usage, True), (caps 2 2, bigUsage, True)] $ \(limits, tokens, told) -> do
        (model, _) <- scripted [answerWith "end_turn" tokens [ask "t1" "read", ask "t2" "finish"]]
        result <- runPass model{modelWindow = 100_000} (budget 10) countingPass{passCaps = limits} start
        testAtLimit (resultState result) `shouldBe` told

    it "does not count a finish beside a decision that was refused" $ do
      (model, requests) <- scripted [answer [ask "t1" "decide", ask "t2" "finish"], answer [ask "t3" "finish"]]
      result <- runPass model (budget 10) countingPass start
      resultTurns result `shouldBe` 2
      testDone (resultState result) `shouldBe` True
      sent <- requests
      map (resultsIn . last . messagesOf) (drop 1 sent)
        `shouldBe` [
                     [ ("t1", said (failure "no such item"), True)
                     , ("t2", said (failure "finish was not applied: a call in this answer was refused or failed; read it, fix it or leave it out, then call finish again"), True)
                     ]
                   ]

    it "tells the model when it calls a tool the pass does not have" $ do
      (model, requests) <- scripted [answer [ask "t1" "delete_everything"], answer [ask "t2" "finish"]]
      _ <- runPass model (budget 10) countingPass start
      sent <- requests
      map (resultsIn . last . messagesOf) (drop 1 sent) `shouldBe` [[("t1", said (failure "no tool delete_everything in this pass"), True)]]

    it "tells the model why a tool failed, of a failed request the reason alone" $ do
      (model, requests) <- scripted [answer [ask "t1" "read"], answer [ask "t2" "finish"]]
      let unanswered = Client.HttpExceptionRequest Client.defaultRequest Client.ResponseTimeout
          failing tool = if toolName tool == "read" then tool{toolRun = \_ _ -> throwIO unanswered} else tool
      _ <- runPass model (budget 10) countingPass{passTools = map failing (passTools countingPass)} start
      sent <- requests
      map (resultsIn . last . messagesOf) (drop 1 sent) `shouldBe` [[("t1", said (failure "tool failed: ResponseTimeout"), True)]]

    it "stops when the API declines, with the category it names" $ do
      let declined = object ["content" .= ([] :: [Value]), "stop_reason" .= ("refusal" :: Text), "stop_details" .= object ["category" .= ("cyber" :: Text)], "usage" .= usage]
      (model, _) <- scripted [declined]
      result <- runPass model (budget 10) countingPass start
      resultStopped result `shouldBe` Just "the model declined (category cyber)"

    it "stops when another model served the turn, since that model has no price" $ do
      let other = object ["model" .= ("claude-haiku-9" :: Text), "content" .= [ask "t1" "read"], "stop_reason" .= ("tool_use" :: Text), "usage" .= usage]
      (model, _) <- scripted [other]
      result <- runPass model (budget 10) countingPass start
      resultStopped result `shouldBe` Just "the API answered with the model claude-haiku-9, which has no price"

    it "takes a dated name of the asked model as the asked model" $ do
      let dated = object ["model" .= ("claude-opus-5-5-20261001" :: Text), "content" .= [ask "t1" "finish"], "stop_reason" .= ("tool_use" :: Text), "usage" .= usage]
      (model, _) <- scripted [dated]
      result <- runPass model (budget 10) countingPass start
      resultStopped result `shouldBe` Nothing

    it "returns a model error as the pass's stop" $ do
      (model, _) <- scripted []
      result <- runPass model{modelTurn = \_ -> pure (Left "the model's API could not be reached")} (budget 10) countingPass start
      resultStopped result `shouldBe` Just "the model's API could not be reached"

  describe "turnCost" $ do
    it "prices the worst case: every token at the dearest rate, plus a full answer" $
      turnCost (Price 4 5 0.2 20) 32_000 1000 `shouldBe` (1000 * 5 + 32000 * 20) / 1e6

  describe "overBudget" $ do
    it "takes the limit itself as inside the budget" $ do
      overBudget 1.0 1.0 `shouldBe` False
      overBudget 1.01 1.0 `shouldBe` True

-- | The tokens of an answer to a request of 100,000 tokens.
bigUsage :: Value
bigUsage = object ["input_tokens" .= (100_000 :: Int), "output_tokens" .= (5 :: Int)]

-- What the model was sent ------------------------------------------------

member :: Key -> Value -> Value
member name = \case
  Object members -> fromMaybe Null (KeyMap.lookup name members)
  _ -> Null

messagesOf :: Value -> [Value]
messagesOf request = case member "messages" request of
  Array messages -> toList messages
  _ -> []

userSays :: Text -> Value
userSays text = object ["role" .= ("user" :: Text), "content" .= text]

-- | The tool results of a message: each call's id, what the tool
-- answered, and whether the result is marked as an error.
resultsIn :: Value -> [(Text, Text, Bool)]
resultsIn message =
  [ (ident, answered, member "is_error" result == Bool True)
  | result <- listOf (member "content" message)
  , String ident <- [member "tool_use_id" result]
  , String answered <- take 1 (map (member "text") (listOf (member "content" result)))
  ]

-- | The line on what the pass has left, of each tool result of a message.
leftIn :: Value -> [Text]
leftIn message = [line | result <- listOf (member "content" message), String line <- drop 1 (map (member "text") (listOf (member "content" result)))]

-- | The lines on what the pass has left, in each request after the first.
linesLeft :: Budget -> Pass TestState -> [Value] -> IO [[Text]]
linesLeft limits pass answers = do
  (model, requests) <- scripted answers
  _ <- runPass model limits pass start
  map (leftIn . last . messagesOf) . drop 1 <$> requests

listOf :: Value -> [Value]
listOf = \case
  Array values -> toList values
  _ -> []

-- State and pass ---------------------------------------------------------

data TestState = TestState {testCount :: Int, testDone :: Bool, testAtLimit :: Bool}

start :: TestState
start = TestState{testCount = 0, testDone = False, testAtLimit = False}

-- | A pass with a read that counts its calls, a decision that is always
-- refused, and a finish.
countingPass :: Pass TestState
countingPass =
  Pass
    { passName = "test"
    , passSystem = ["You are a test."]
    , passFirstMessage = "Begin."
    , passEffort = "high"
    , passTools = [tool "read" False (\s -> (s{testCount = testCount s + 1}, object [])), tool "decide" True (,failure "no such item"), tool "finish" True (\s -> (s{testDone = True}, object []))]
    , passCaps = caps 10 10
    , passFinished = testDone
    , passReopen = \s -> s{testDone = False}
    , passAtLimit = \s -> s{testAtLimit = True}
    , passLimitNote = "Decide now."
    , passTranscript = Nothing
    }
  where
    tool name decision run =
      Tool{toolName = name, toolDescription = name, toolSchema = object [], toolDecision = decision, toolRun = \s _ -> pure (run s)}
