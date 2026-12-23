-- | The test host's service: it loads the queue of plans, starts one worker
-- thread that runs the waiting plans one at a time, and answers the routes of
-- "Dfreview.Host.Routes" on the loopback until stopped. The worker runs the
-- plans with 'Dfreview.Job.Sandbox.sandboxJob' and signs the result with the
-- host's key.
module Dfreview.Host.Server
  ( startHost
  ) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (MVar, newMVar)
import Control.Exception (SomeException, try)
import Control.Monad (forever, void)
import Data.Function ((&))
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Dfreview.Host.Config (HostConfig (..), keyEntry, queueFile)
import Dfreview.Host.Oidc.Keys (newJwksCache)
import Dfreview.Host.Queue
import Dfreview.Host.Queue.Store (loadPlans, modifyAndSave, savePlans, say, untilSaved)
import Dfreview.Host.Routes (application, issuer)
import Dfreview.Host.Run (runPlan)
import Dfreview.Http (newHttp)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setOnException, setPort)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)
import System.Posix.Files (setFileMode)

-- | Start the service: take the plans' folder, print the key that
-- @config\/test-host.json@ must list, run the worker, and answer on the
-- loopback until stopped.
startHost :: HostConfig -> IO ()
startHost config = do
  http <- newHttp (1024 * 1024)
  cache <- newJwksCache http issuer
  createDirectoryIfMissing True plansFolder
  setFileMode plansFolder 0o700
  say $
    "listening on port "
      <> T.pack (show (configPort config))
      <> ", its results signed with the key "
      <> configKeyId config
      <> "; its entry for config/test-host.json is"
  hPutStrLn stderr ("  " <> T.unpack (keyEntry (configKeyPublic config)))
  say (maybe "built from no commit, so it takes no plan" ("built from commit " <>) (configCommit config))
  loaded <- loadPlans (queueFile config)
  plans <- case loaded of
    Left why -> do
      say why
      exitFailure
    Right plans -> pure plans
  now <- getCurrentTime
  let initial = forget now (afterRestart (configCommit config) plans)
  savePlans (queueFile config) initial
  state <- newMVar initial
  worker config state
  let settings =
        defaultSettings
          & setPort (configPort config)
          & setHost "127.0.0.1"
          & setOnException (\_ err -> say (T.pack (show err)))
  runSettings settings (application config cache state)
  where
    plansFolder = configData config </> "plans"

-- | Change the queue and save it, trying again every ten seconds until the
-- save succeeds, so that a full disk does not end the thread that asks.
changeQueue :: HostConfig -> MVar (Map Text PlanRecord) -> (Map Text PlanRecord -> IO (Map Text PlanRecord, a)) -> IO a
changeQueue config state = untilSaved 10 . modifyAndSave (queueFile config) state

-- | The worker thread: take the waiting plan the host took first, run it,
-- and say what became of it. When nothing waits, look again a second later.
worker :: HostConfig -> MVar (Map Text PlanRecord) -> IO ()
worker config state = void . forkIO . forever $ do
  next <- changeQueue config state (pure . startNext)
  case next of
    Nothing -> threadDelay 1000000
    Just record -> do
      outcome <- try (runPlan config record) :: IO (Either SomeException ())
      let errorText = either (Just . T.pack . show) (const Nothing) outcome
      changeQueue config state $ \plans ->
        pure (finishPlan (planRecordId record) errorText plans, ())
