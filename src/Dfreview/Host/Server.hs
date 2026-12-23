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
import Dfreview.Host.Queue.Store (loadPlans, modifyAndSave, savePlans)
import Dfreview.Host.Routes (application, issuer)
import Dfreview.Host.Run (runPlan)
import Dfreview.Http (newHttp)
import Network.Wai.Handler.Warp (defaultSettings, runSettings, setHost, setOnException, setPort)
import System.Directory (createDirectoryIfMissing)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (hPutStrLn, stderr)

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
  hPutStrLn stderr ("dfreview-host: " <> maybe "built from no commit, so it takes no plan" (("built from commit " <>) . T.unpack) (configCommit config))
  loaded <- loadPlans (queueFile config)
  plans <- case loaded of
    Left why -> do
      hPutStrLn stderr ("dfreview-host: " <> T.unpack why)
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
          & setOnException (\_ err -> hPutStrLn stderr ("dfreview-host: " <> show err))
  runSettings settings (application config cache state)
  where
    plansFolder = configData config </> "plans"

-- | The worker thread: take the waiting plan the host took first, run it,
-- and say what became of it. When nothing waits, look again a second later.
worker :: HostConfig -> MVar (Map Text PlanRecord) -> IO ()
worker config state = void . forkIO . forever $ do
  next <- modifyAndSave (queueFile config) state (pure . startNext)
  case next of
    Nothing -> threadDelay 1000000
    Just record -> do
      outcome <- try (runPlan config record) :: IO (Either SomeException ())
      let errorText = either (Just . T.pack . show) (const Nothing) outcome
      modifyAndSave (queueFile config) state $ \plans ->
        pure (finishPlan (planRecordId record) errorText plans, ())
