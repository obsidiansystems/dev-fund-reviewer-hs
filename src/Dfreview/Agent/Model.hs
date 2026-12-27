-- | The model a pass talks to: its name, its price, its two sizes, and a
-- function that answers one request. 'modelFromEnv' makes the real one,
-- which posts to Anthropic's Messages API with the key of the
-- environment. Tests make one that replays scripted answers.
module Dfreview.Agent.Model
  ( Model (..)
  , modelFromEnv
  , modelKey
  , apiMessage
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, toException, try)
import Data.Aeson (Value, decode', eitherDecode', encode, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Config (Root)
import Dfreview.Config.Limits (Limits (..), ModelLimits (..))
import Dfreview.Config.Prices (Price, loadPrice)
import Dfreview.Text (failureLine, plural)
import Network.HTTP.Client qualified as Client
import Network.HTTP.Client.TLS (newTlsManagerWith, tlsManagerSettings)
import Network.HTTP.Types (statusCode)
import System.Environment (lookupEnv)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

-- | A model that answers one turn.
data Model = Model
  { modelId :: Text
  , modelPrice :: Price
  , modelMaxOutput :: Int
  -- ^ The longest answer a turn may have, in tokens.
  , modelWindow :: Int
  -- ^ How many tokens a request and its answer may hold together.
  , modelTurn :: Value -> IO (Either Text Value)
  -- ^ A Messages API request body to its response body.
  }

-- | The model of @config/limits.json@ with the key of the environment, or
-- why no model is called. A model without a price is never called, so
-- that every turn can be charged.
modelFromEnv :: Root -> Limits -> IO (Either Text Model)
modelFromEnv root limits = do
  agent <- lookupEnv "DFREVIEW_AGENT"
  key <- lookupEnv "ANTHROPIC_API_KEY"
  let settings = limitsModel limits
      name = modelName settings
  case modelKey agent key of
    Left why -> pure (Left why)
    Right secret -> do
      priced <- try (loadPrice root name)
      case priced of
        Left (why :: SomeException) -> pure (Left ("the model has no price, so it is never called: " <> T.pack (show why)))
        Right price -> do
          manager <- newTlsManagerWith tlsManagerSettings{Client.managerResponseTimeout = Client.responseTimeoutMicro 600_000_000}
          pure . Right $
            Model
              { modelId = name
              , modelPrice = price
              , modelMaxOutput = modelMaxOutputTokens settings
              , modelWindow = modelContextWindow settings
              , modelTurn = post manager secret retryWaits . encode
              }

-- | The key the model is called with, given @DFREVIEW_AGENT@ and
-- @ANTHROPIC_API_KEY@, or why no model is called. The key is taken without
-- the white space around it, such as the line break of a pasted line. An
-- empty one is no key: GitHub Actions passes empty text for a secret that
-- is not set.
modelKey :: Maybe String -> Maybe String -> Either Text Text
modelKey (Just "off") _ = Left "the model is switched off"
modelKey _ key = case T.strip . T.pack <$> key of
  Just secret | not (T.null secret) -> Right secret
  _ -> Left "no model credentials"

-- | The seconds to wait before each new try of a request that failed in
-- a way that may pass, about four minutes in all: a pass that gives up can
-- cost the review its verdicts.
retryWaits :: [Int]
retryWaits = [2, 4, 8, 16, 32, 60, 60, 60]

-- | POST one request to the Messages API, with a ten-minute timeout.
--
-- An answer of 429 or of 500 and over is asked for again, and so is a
-- request that got no answer because the connection failed, each time with
-- a line in the job's log that says why. The wait is the next of
-- 'retryWaits', or what the API's @retry-after@ header asks for when that
-- is longer, up to a minute. A request that timed out is not sent again: it
-- has already taken ten minutes of the review's time.
post :: Client.Manager -> Text -> [Int] -> BL.ByteString -> IO (Either Text Value)
post manager secret waits body = do
  outcome <- try (Client.httpLbs request manager)
  case outcome of
    -- only the kind of failure is shown: the request holds the key
    Left (Client.HttpExceptionRequest _ Client.ResponseTimeout) -> pure (Left "the request to the model's API timed out")
    Left err@Client.HttpExceptionRequest{} -> again Nothing ("the model's API could not be reached: " <> failureLine (toException err))
    Left (Client.InvalidUrlException _ why) -> pure (Left (T.pack why))
    Right response -> answered response
  where
    answered response
      | code == 429 || code >= 500 = again asked status
      | code >= 200 && code < 300 = pure (either (Left . ("the model's answer is not JSON: " <>) . T.pack) Right (eitherDecode' bytes))
      | otherwise = pure (Left (T.intercalate ": " (status : maybeToList (apiMessage bytes))))
      where
        code = statusCode (Client.responseStatus response)
        status = "the model's API answered " <> T.pack (show code)
        bytes = Client.responseBody response
        asked = readMaybe . BC.unpack =<< lookup "retry-after" (Client.responseHeaders response)

    again asked why = case waits of
      [] -> pure (Left (why <> ", also after " <> T.pack (show (length retryWaits)) <> " more tries"))
      seconds : later -> do
        let wait = min 60 (maybe seconds (max seconds) asked)
        hPutStrLn stderr (T.unpack ("dfreview: " <> why <> "; sent again in " <> plural wait "second"))
        threadDelay (wait * 1_000_000)
        post manager secret later body

    request =
      (Client.parseRequest_ "https://api.anthropic.com/v1/messages")
        { Client.method = "POST"
        , Client.requestHeaders =
            [ ("content-type", "application/json")
            , ("x-api-key", TE.encodeUtf8 secret)
            , ("anthropic-version", "2023-06-01")
            ]
        , Client.requestBody = Client.RequestBodyLBS body
        }

-- | The message of an error as the Messages API answers one, such as
-- @invalid x-api-key@, without the full stop at its end, since the sentence
-- that quotes it has its own. An answer of another form, such as the page
-- of a gateway, has none.
apiMessage :: BL.ByteString -> Maybe Text
apiMessage bytes = T.take 300 . T.dropWhileEnd (== '.') <$> (decode' bytes >>= parseMaybe message)
  where
    message = withObject "error answer" (\answer -> answer .: "error" >>= (.: "message"))
