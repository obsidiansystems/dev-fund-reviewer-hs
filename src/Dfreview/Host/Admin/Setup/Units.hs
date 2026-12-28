-- | The systemd side of the test host: the slice that caps all runs, the
-- units that restore the firewall after a reboot and run the reaper, and
-- the @dfreview-host@ service with its settings and its signing key.
--
-- The slice, the service's unit, its settings and its key may be the
-- operator's own, so one that is already there is kept. The maintenance
-- units are the bot's, and 'installUnits' writes them again each time.
module Dfreview.Host.Admin.Setup.Units
  ( unitDir
  , maintenanceUnits
  , installSlice
  , installUnits
  , installService
  ) where

import Control.Monad (forM_, void, when)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Config (Root, rootFile)
import Dfreview.Host.Admin.EnvFile (hostSettingsFile, makeSettingsDir, readSetting, setting)
import Dfreview.Host.Admin.Slice (sliceUnit, wantedLimits)
import Dfreview.Host.Config (ensureKey)
import Dfreview.Process (cmd, inherit, must, succeeds)
import Dfreview.Sandbox.Names (sliceName)
import System.Directory (copyFile, createDirectoryIfMissing, doesPathExist)
import System.FilePath (takeDirectory, (</>))
import System.Posix.Files (setFileMode)

-- | Where systemd looks for the host's own units.
unitDir :: FilePath
unitDir = "/etc/systemd/system"

-- | The units that keep the host in order: the firewall rules after each
-- start of Docker, and the reaper every five minutes.
maintenanceUnits :: [FilePath]
maintenanceUnits = ["dfr-sbx-egress.service", "dfr-sbx-reap.service", "dfr-sbx-reap.timer"]

-- | A unit file as it is in the bot's own files.
unitSource :: Root -> FilePath -> FilePath
unitSource root unit = rootFile root ("sandbox/host/systemd" </> unit)

-- | Create and start the slice, unless the host has one already.
installSlice :: IO ()
installSlice = do
  let slice = T.unpack sliceName
  exists <- succeeds (cmd "systemctl" ["cat", slice])
  if exists
    then putStrLn (slice <> " exists; it is kept")
    else do
      TIO.writeFile (unitDir </> slice) (sliceUnit wantedLimits)
      void (must (cmd "systemctl" ["daemon-reload"]))
      void (must (cmd "systemctl" ["start", slice]))
  inherit (cmd "systemctl" ["show", slice, "-p", "CPUQuotaPerSecUSec", "-p", "MemoryMax", "-p", "TasksMax"])

-- | Install the maintenance units, enable them and start them.
installUnits :: Root -> IO ()
installUnits root = do
  forM_ maintenanceUnits $ \unit -> do
    copyFile (unitSource root unit) (unitDir </> unit)
    setFileMode (unitDir </> unit) 0o644
  void (must (cmd "systemctl" ["daemon-reload"]))
  inherit (cmd "systemctl" ["enable", "--now", "dfr-sbx-egress.service", "dfr-sbx-reap.timer"])

-- | Set up the @dfreview-host@ service: its settings file, copied from the
-- example; its signing key, in the file the settings name; and its unit.
-- It prints the key's public entry and what is left for the operator to
-- do. It neither enables nor starts the service.
installService :: Root -> IO ()
installService root = do
  let example = rootFile root "sandbox/host/dfreview-host.env.example"
  settingsThere <- doesPathExist hostSettingsFile
  if settingsThere
    then putStrLn (hostSettingsFile <> " exists; it is kept")
    else do
      makeSettingsDir
      -- the file is created so that only root can read it
      copyFile example hostSettingsFile
      setFileMode hostSettingsFile 0o600
      putStrLn ("installed " <> hostSettingsFile <> " from the example, readable by root only")
  keyFile <- readSetting hostSettingsFile "DFREVIEW_HOST_KEY_FILE"
  entry <- case keyFile of
    Nothing -> fail (hostSettingsFile <> " does not set DFREVIEW_HOST_KEY_FILE; the service does not start without it")
    Just path -> do
      createDirectoryIfMissing True (takeDirectory (T.unpack path))
      ensureKey (T.unpack path)
  let unit = unitDir </> "dfreview-host.service"
  unitThere <- doesPathExist unit
  if unitThere
    then putStrLn (unit <> " exists; it is kept")
    else do
      copyFile (unitSource root "dfreview-host.service") unit
      setFileMode unit 0o644
      void (must (cmd "systemctl" ["daemon-reload"]))
      putStrLn ("installed " <> unit)
  audience <- readSetting hostSettingsFile "DFREVIEW_HOST_AUDIENCE"
  placeholder <- setting "DFREVIEW_HOST_AUDIENCE" <$> TIO.readFile example
  putStrLn ""
  putStrLn "The host key's entry for config/test-host.json:"
  TIO.putStrLn ("  " <> entry)
  putStrLn ""
  putStrLn "The service is set up but not started. What is left to do:"
  when (audience == placeholder) $
    putStrLn ("  - In " <> hostSettingsFile <> ", set DFREVIEW_HOST_AUDIENCE to the value of the variable of that name in the Fund's repository.")
  putStrLn "  - Add the entry above to \"keys\" in config/test-host.json of the bot's repository, by pull request."
  putStrLn "  - systemctl enable --now dfreview-host.service"
  putStrLn "  - dfreview-host check"
