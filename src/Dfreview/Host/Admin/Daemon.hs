-- | Changes to Docker's settings file, @\/etc\/docker\/daemon.json@, which
-- is where a container runtime such as gVisor is registered.
--
-- The test host may run other people's containers, so the Docker daemon is
-- never restarted. Every change is backed up, validated with
-- @dockerd --validate@ and applied with @systemctl reload docker@.
-- Afterwards the daemon's process id and the start time of every container
-- that is not ours are compared with what they were before: both must be
-- unchanged.
module Dfreview.Host.Admin.Daemon
  ( daemonFile
  , withRuntime
  , withoutRuntime
  , editDaemonJson
  , backupDaemonJson
  , DockerSnapshot (..)
  , dockerSnapshot
  , dockerUnchanged
  , registeredRuntimes
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (unless, void, when)
import Data.Aeson (Value (..), decodeStrict')
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Data.Time (defaultTimeLocale, formatTime, getCurrentTime)
import Dfreview.Json (encodePretty, readJsonFile)
import Dfreview.Process (Finished (..), cmd, must, output, run)
import Dfreview.Sandbox.Names (ownedPrefix)
import System.Directory (copyFileWithMetadata, doesFileExist, removeFile, renameFile)
import System.Posix.Files (setFileMode)

-- | Docker's settings file.
daemonFile :: FilePath
daemonFile = "/etc/docker/daemon.json"

-- | The settings with a runtime registered under a name. Settings that
-- are not a JSON object are returned as they are.
withRuntime :: Text -> Value -> Value -> Value
withRuntime name definition = \case
  Object top -> Object (KeyMap.insert "runtimes" (Object (KeyMap.insert (Key.fromText name) definition (runtimesOf top))) top)
  other -> other

-- | The settings without the runtime of that name.
withoutRuntime :: Text -> Value -> Value
withoutRuntime name = \case
  Object top
    | KeyMap.member "runtimes" top ->
        Object (KeyMap.insert "runtimes" (Object (KeyMap.delete (Key.fromText name) (runtimesOf top))) top)
  other -> other

runtimesOf :: KeyMap.KeyMap Value -> KeyMap.KeyMap Value
runtimesOf top = case KeyMap.lookup "runtimes" top of
  Just (Object runtimes) -> runtimes
  _ -> KeyMap.empty

-- | Apply a change to Docker's settings without restarting Docker. When
-- the change leaves the settings as they are, nothing is written.
editDaemonJson :: (Value -> Value) -> IO ()
editDaemonJson change = do
  present <- doesFileExist daemonFile
  current <-
    if present
      then readJsonFile daemonFile >>= either (fail . T.unpack) pure
      else pure (Object KeyMap.empty)
  let changed = change current
  if changed == current
    then putStrLn "daemon.json unchanged"
    else do
      backupDaemonJson
      let new = daemonFile <> ".dfr-sbx.new"
      BS.writeFile new (encodePretty changed)
      setFileMode new 0o644
      validated <- run (cmd "dockerd" ["--validate", "--config-file", new])
      unless (finishedExit validated == 0) $ do
        removeFile new
        fail ("dockerd does not accept the new settings: " <> T.unpack (T.strip (finishedErr validated)))
      before <- dockerSnapshot
      renameFile new daemonFile
      void (must (cmd "systemctl" ["reload", "docker"]))
      dockerUnchanged before

-- | Keep a dated copy of Docker's settings, when there are any.
backupDaemonJson :: IO ()
backupDaemonJson = do
  present <- doesFileExist daemonFile
  when present $ do
    now <- getCurrentTime
    let backup = daemonFile <> ".bak-dfr-sbx-" <> formatTime defaultTimeLocale "%Y%m%d-%H%M%S" now
    copyFileWithMetadata daemonFile backup
    putStrLn ("daemon.json backed up to " <> backup)

-- | What must not change when Docker reloads its settings.
data DockerSnapshot = DockerSnapshot
  { snapshotPid :: Text
  -- ^ The process id of the Docker daemon.
  , snapshotOthers :: Text
  -- ^ The name and start time of every running container that is not ours.
  }
  deriving stock (Eq, Show)

-- | Docker's process and the other running containers, read before a
-- reload of its settings so that 'dockerUnchanged' can check the reload
-- restarted nothing.
dockerSnapshot :: IO DockerSnapshot
dockerSnapshot = do
  pid <- must (cmd "systemctl" ["show", "-p", "MainPID", "--value", "docker"])
  names <- must (cmd "docker" ["ps", "--format", "{{.Names}}"])
  let others = sort (filter (not . T.isPrefixOf ownedPrefix) (T.lines names))
  started <-
    if null others
      then pure ""
      else must (cmd "docker" (["inspect", "-f", "{{.Name}} {{.State.StartedAt}}"] <> map T.unpack others))
  pure DockerSnapshot{snapshotPid = pid, snapshotOthers = started}

-- | Fail unless Docker is the same process as in the snapshot and no other
-- container has been restarted since.
dockerUnchanged :: DockerSnapshot -> IO ()
dockerUnchanged before = do
  threadDelay 2_000_000
  after <- dockerSnapshot
  when (snapshotPid before /= snapshotPid after) $
    fail "dockerd restarted; this should not happen"
  when (snapshotOthers before /= snapshotOthers after) $
    fail . T.unpack $
      "a container's start time changed. Before:\n" <> snapshotOthers before <> "\nAfter:\n" <> snapshotOthers after
  TIO.putStrLn ("dockerd PID " <> snapshotPid before <> " and the other containers' start times are unchanged")

-- | The names of the runtimes Docker has registered; 'Nothing' when Docker
-- does not answer.
registeredRuntimes :: IO (Maybe [Text])
registeredRuntimes = do
  printed <- output (cmd "docker" ["info", "--format", "{{json .Runtimes}}"])
  pure (Map.keys <$> (printed >>= decodeStrict' . TE.encodeUtf8 :: Maybe (Map Text Value)))
