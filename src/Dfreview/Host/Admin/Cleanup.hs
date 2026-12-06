-- | Removing what the test environment put on its host.
--
-- 'cleanSessions' removes every session's containers, volumes, networks and
-- folders at once, whatever their deadlines. 'cleanAll' also removes the
-- maintenance units, the egress network with its firewall rules, the two
-- images, the optional KVM runtime and the folder of sessions.
--
-- Neither removes gVisor, the slice, the @dfreview-host@ service with its
-- settings and key, or the pulled LocalNet images and compose trees.
module Dfreview.Host.Admin.Cleanup
  ( cleanSessions
  , cleanAll
  ) where

import Control.Monad (forM_, void, when)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Host.Admin.Daemon (daemonFile, editDaemonJson, withoutRuntime)
import Dfreview.Host.Admin.Egress qualified as Egress
import Dfreview.Host.Admin.Reap (listResources, owned, removeResource, resourceText, sessionDirs)
import Dfreview.Host.Admin.Setup.Gvisor (kvmRuntime)
import Dfreview.Host.Admin.Setup.Units (maintenanceUnits, unitDir)
import Dfreview.Process (cmd, must, output, run)
import Dfreview.Sandbox.Disk (removeSessionDir)
import Dfreview.Sandbox.Names (sandboxRoot)
import System.Directory (doesFileExist, removeFile, removePathForcibly)
import System.FilePath ((</>))

-- | Remove every session's resources and folders now.
cleanSessions :: IO ()
cleanSessions = do
  resources <- concatMap (filter owned) <$> mapM listResources [minBound .. maxBound]
  forM_ resources $ \resource -> do
    TIO.putStrLn ("removing " <> resourceText resource)
    removeResource resource
  root <- sandboxRoot
  dirs <- sessionDirs root
  forM_ dirs $ \dir -> do
    putStrLn ("removing the folder " <> dir)
    removeSessionDir dir
  putStrLn "sessions clean"

-- | 'cleanSessions', and then everything else the setup added that is
-- used by sessions only.
cleanAll :: IO ()
cleanAll = do
  cleanSessions
  forM_ (reverse maintenanceUnits) $ \unit -> do
    installed <- doesFileExist (unitDir </> unit)
    when installed $ do
      void (run (cmd "systemctl" ["disable", "--now", unit]))
      removeFile (unitDir </> unit)
      putStrLn ("removed " <> unit)
  void (must (cmd "systemctl" ["daemon-reload"]))
  Egress.down
  forM_ ["dfreview-run", "dfreview-proxy"] $ \repository -> do
    tags <- output (cmd "docker" ["image", "ls", repository, "--format", "{{.Repository}}:{{.Tag}}"])
    forM_ (T.lines (fromMaybe "" tags)) $ \tag -> do
      void (run (cmd "docker" ["rmi", T.unpack tag]))
      TIO.putStrLn ("removed the image " <> tag)
  hasSettings <- doesFileExist daemonFile
  when hasSettings (editDaemonJson (withoutRuntime kvmRuntime))
  root <- sandboxRoot
  removePathForcibly root
  putStrLn ("removed " <> root)
