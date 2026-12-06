-- | The test host's HTTP service: three routes, a queue of plans in memory,
-- and one worker thread that runs them, one at a time, with
-- 'Dfreview.Job.Sandbox.sandboxJob'. A plan arrives with a GitHub OIDC
-- token whose audience names the sha256 of its body; the worker signs the
-- result with the host's key. What the host decides about a plan is in
-- "Dfreview.Host.Queue"; this module only reads requests and answers.
module Dfreview.Host.Server
  ( startHost
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, modifyMVar, modifyMVar_, newMVar, readMVar)
import Control.Exception (SomeException, try)
import Control.Monad (forever, void)
import Data.Aeson (eitherDecodeStrict', encode, object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (byteString)
import Data.Function ((&))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Config (fundRepo)
import Dfreview.Host.Config (HostConfig (..), keyEntry)
import Dfreview.Host.Oidc
import Dfreview.Host.Oidc.Keys (JWKSet, JwksCache, cachedJwks, newJwksCache)
import Dfreview.Host.Plan (PlanBody (..), parseBody)
import Dfreview.Host.Queue
import Dfreview.Host.Run (planFolder, runPlan, writePlan)
import Dfreview.Http (newHttp)
import Dfreview.Json (sha256Hex)
import Dfreview.Types.Sandbox (LogFile (..), SandboxResult (..), Signed (..))
import Network.HTTP.Types (Status, hAuthorization, methodGet, methodPost, status200, status202, status400, status401, status404, status405, status413, status429, status503)
import Network.Wai (Application, Request, Response, getRequestBodyChunk, pathInfo, requestHeaders, requestMethod, responseBuilder, responseLBS)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setOnException, setPort)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

-- | GitHub's token issuer.
issuer :: Text
issuer = "https://token.actions.githubusercontent.com"

-- | The largest plan the host reads.
bodyCap :: Int
bodyCap = 8 * 1024 * 1024

-- | Start the service: take the plans' folder, print the key that
-- @config\/test-host.json@ must list, run the worker, and answer on the
-- loopback until stopped.
startHost :: HostConfig -> IO ()
startHost config = do
  http <- newHttp (1024 * 1024)
  cache <- newJwksCache http issuer
  createDirectoryIfMissing True plansFolder
  hPutStrLn stderr $
    "dfreview-host: listening on port "
      <> show (configPort config)
      <> ", its results signed with the key "
      <> T.unpack (configKeyId config)
      <> "; its entry for config/test-host.json is"
  hPutStrLn stderr ("  " <> T.unpack (keyEntry (configKeyPublic config)))
  state <- newMVar Map.empty
  worker config state
  let settings =
        defaultSettings
          & setPort (configPort config)
          & setHost "127.0.0.1"
          & setOnException (\_ err -> hPutStrLn stderr ("dfreview-host: " <> show err))
  runSettings settings (application config cache state)
  where
    plansFolder = configData config </> "plans"

-- | The worker thread: take the waiting plan the host took first, run it,
-- and say what became of it. When nothing waits, look again a second later.
worker :: HostConfig -> MVar (Map Text PlanRecord) -> IO ()
worker config state = void . forkIO . forever $ do
  next <- modifyMVar state (pure . startNext)
  case next of
    Nothing -> threadDelay 1000000
    Just record -> do
      outcome <- try (runPlan config record) :: IO (Either SomeException ())
      let errorText = either (Just . T.pack . show) (const Nothing) outcome
      modifyMVar_ state (pure . finishPlan (planRecordId record) errorText)

-- | The service's routes.
application :: HostConfig -> JwksCache -> MVar (Map Text PlanRecord) -> Application
application config cache state request respond = do
  now <- getCurrentTime
  handle config cache state now request >>= respond

-- | The answer to one request: one of the three plan routes, or no such
-- route.
handle :: HostConfig -> JwksCache -> MVar (Map Text PlanRecord) -> UTCTime -> Request -> IO Response
handle config cache state now request
  | path == ["v1", "plans"] = postPlan config cache state now request
  | ["v1", "plans", planId] <- path, isPlanId planId = getPlan config state planId request
  | ["v1", "plans", planId, "logs", name] <- path, isPlanId planId = getLog config state planId name request
  | otherwise = pure (answer status404 "no such route")
  where
    path = pathInfo request

-- | A plan's id: 32 hex characters.
isPlanId :: Text -> Bool
isPlanId text = T.length text == 32 && T.all (`elem` ("0123456789abcdef" :: String)) text

-- | The service's answer to a refused request.
answer :: Status -> Text -> Response
answer status message =
  responseLBS status [("Content-Type", "application/json")] (encode (object ["error" .= message]))

-- | A plan arrives: its token names the digest of its body, so the body is
-- read first. Nothing of the body is used before the token passes.
postPlan :: HostConfig -> JwksCache -> MVar (Map Text PlanRecord) -> UTCTime -> Request -> IO Response
postPlan config cache state now request
  | requestMethod request /= methodPost = pure (answer status405 "plans are sent with POST")
  | otherwise = do
      token <- bearerOf request
      case token of
        Nothing -> pure (answer status401 "the request has no bearer token")
        Just value -> do
          body <- readBody request
          case body of
            Left tooLarge -> pure tooLarge
            Right bytes -> case parseBody bytes of
              Left refusal -> pure (answer status400 refusal)
              Right planBody -> do
                keys <- cachedJwks cache now
                case keys of
                  Left problem -> pure (answer status503 problem)
                  Right jwks -> acceptPlan config state now jwks planBody bytes value
  where
    readBody r = go [] 0
      where
        go chunks total = do
          chunk <- getRequestBodyChunk r
          if BS.null chunk
            then pure (Right (BS.concat (reverse chunks)))
            else
              let total' = total + BS.length chunk
               in if total' > bodyCap
                    then pure (Left (answer status413 "the plan is larger than 8388608 bytes"))
                    else go (chunk : chunks) total'

-- | The bearer token of a request, without the word @Bearer@.
bearerOf :: Request -> IO (Maybe Text)
bearerOf request =
  pure $ do
    header <- lookup hAuthorization (requestHeaders request)
    text <- either (const Nothing) pure (TE.decodeUtf8' header)
    rest <- T.stripPrefix "Bearer " text
    let token = T.strip rest
    if T.null token then Nothing else Just token

-- | The token is checked against the body's digest and the plan's run and
-- attempt, and the plan taken within the day's limit. Taken again, the same
-- body gets the plan of the first request.
acceptPlan :: HostConfig -> MVar (Map Text PlanRecord) -> UTCTime -> JWKSet -> PlanBody -> ByteString -> Text -> IO Response
acceptPlan config state now jwks planBody bytes token = do
  let expected =
        Expected
          { expectedIssuer = issuer
          , expectedAudience = configAudience config
          , expectedPlanSha256 = sha256Hex bytes
          , expectedRepository = fundRepo
          , expectedRepositoryId = configRepositoryId config
          , expectedOwnerId = configOwnerId config
          , expectedRun = bodyRun planBody
          , expectedAttempt = bodyAttempt planBody
          }
  case verifyToken expected jwks now token of
    Left refusal -> pure (answer status401 refusal)
    Right _claims -> do
      taken <-
        modifyMVar state $ \plans ->
          case takePlan plans (bodyIssue planBody) (bodyRun planBody) (bodyAttempt planBody) (sha256Hex bytes) now of
            Left refusal -> pure (plans, Left refusal)
            Right record
              | Map.member (planRecordId record) plans -> pure (plans, Right record)
              | otherwise -> do
                  writePlan config record bytes planBody
                  pure (Map.insert (planRecordId record) record plans, Right record)
      case taken of
        Left refusal -> pure (answer status429 refusal)
        Right record ->
          pure (responseLBS status202 [("Content-Type", "application/json")] (encode (object ["id" .= planRecordId record])))

-- | What became of a plan: its state, the signed result as text, and why it
-- failed.
getPlan :: HostConfig -> MVar (Map Text PlanRecord) -> Text -> Request -> IO Response
getPlan config state planId request
  | requestMethod request /= methodGet = pure (answer status405 "a plan is read with GET")
  | otherwise = do
      plans <- readMVar state
      case Map.lookup planId plans of
        Nothing -> pure (answer status404 "no plan has this id")
        Just record -> do
          sandbox <- readSandbox config planId
          let errorText = case (planRecordState record, sandbox) of
                (Done, Nothing) -> Just "the result is no longer on the host"
                _ -> planRecordError record
          pure $
            responseLBS
              status200
              [("Content-Type", "application/json")]
              (encode (object ["state" .= stateWord (planRecordState record), "sandbox" .= sandbox, "error" .= errorText]))

-- | The plan's result, as the text that was signed, when it is there.
readSandbox :: HostConfig -> Text -> IO (Maybe Text)
readSandbox config planId = do
  let path = planFolder config planId </> "run" </> "sandbox.json"
  there <- doesFileExist path
  if there then Just <$> TIO.readFile path else pure Nothing

-- | One file of a plan's result: only a name that result names, and only
-- while the file still has the sha256 the result signed.
getLog :: HostConfig -> MVar (Map Text PlanRecord) -> Text -> Text -> Request -> IO Response
getLog config state planId name request
  | requestMethod request /= methodGet = pure (answer status405 "a plan's file is read with GET")
  | otherwise = do
      plans <- readMVar state
      case Map.lookup planId plans of
        Nothing -> pure (answer status404 "no plan has this id")
        Just _record -> do
          result <- (>>= resultOfSigned) <$> readSandbox config planId
          case result >>= (`servableLog` name) of
            Nothing -> pure (answer status404 "the plan's result names no such file")
            Just logFile -> serveLog config planId logFile

-- | A signed result's payload.
resultOfSigned :: Text -> Maybe SandboxResult
resultOfSigned text = do
  signed <- either (const Nothing) Just (eitherDecodeStrict' (TE.encodeUtf8 text))
  either (const Nothing) Just (eitherDecodeStrict' (TE.encodeUtf8 (signedPayload signed)))

-- | The log file, read once more and held to the digest the result signed.
serveLog :: HostConfig -> Text -> LogFile -> IO Response
serveLog config planId logFile = do
  let path = planFolder config planId </> "logs" </> T.unpack (logName logFile)
  there <- doesFileExist path
  if not there
    then pure (answer status404 "the file is no longer on the host")
    else do
      bytes <- BS.readFile path
      if sha256Hex bytes /= logSha256 logFile
        then pure (answer status404 "the file on the host is not the one the result names")
        else
          pure
            ( responseBuilder
                status200
                [("Content-Type", "application/octet-stream")]
                (byteString bytes)
            )
