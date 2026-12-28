-- | @dfreview-host check@: inspect the test host and say what is there
-- and what is missing. It runs commands that read and changes nothing.
-- What each line means is decided by the pure functions of
-- "Dfreview.Host.Admin.Check.Rows".
module Dfreview.Host.Admin.Check
  ( checkHost
  , hostRows
  , existing
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (filterM, forM)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Config (Root (..))
import Dfreview.Config.Limits (Limits (..), TestLimits (..), loadLimits)
import Dfreview.Host.Admin.Check.Rows
import Dfreview.Host.Admin.Check.Service (serviceRows)
import Dfreview.Host.Admin.Daemon (registeredRuntimes)
import Dfreview.Host.Admin.Egress (inputDropSetting)
import Dfreview.Host.Admin.Iptables (chainRules, inputDrop, matchesBridge)
import Dfreview.Host.Admin.Slice (parseSliceState)
import Dfreview.Process (Cmd, Finished (..), cmd, output, run, succeeds)
import Dfreview.Sandbox.Images (Pin (..), Pinned (..), findImage, loadImages)
import Dfreview.Sandbox.Localnet (Versions (..), loadVersions)
import Dfreview.Sandbox.Localnet.Tree (imageRefs, imagesFile, pinsDir, treeProblem)
import Dfreview.Sandbox.Names (egressBridge, egressNetwork, localnetRoot, sandboxRoot, sliceName)
import System.Directory (canonicalizePath, doesFileExist, doesPathExist, findExecutable)
import System.FilePath (takeDirectory)

-- | Print every line of the check and say whether the host is ready.
checkHost :: Root -> IO Bool
checkHost root = do
  rows <- hostRows root
  mapM_ (TIO.putStrLn . renderRow) rows
  putStrLn (if ready rows then "ready" else "not ready")
  pure (ready rows)

-- | Every line of the check, in the order the parts of the host are set
-- up.
hostRows :: Root -> IO [Row]
hostRows root =
  concat <$> sequence [dockerRows, limitRows, networkRows, imageRows root, localnetRows root, serviceRows root]

-- | What a command printed, or nothing when it failed.
printed :: Cmd -> IO Text
printed command = fromMaybe "" <$> output command

-- | What a command printed, whatever its exit code. @systemctl is-active@
-- and @systemd-detect-virt@ answer on standard output and also exit with
-- an error for some answers.
answered :: Cmd -> IO Text
answered command = T.strip . finishedOut <$> run command

docker :: [String] -> Cmd
docker = cmd "docker"

-- | The kernel, Docker and the gVisor runtime.
dockerRows :: IO [Row]
dockerRows = do
  kernel <- printed (cmd "uname" ["-r"])
  version <- output (docker ["version", "--format", "{{.Server.Version}}"])
  dockerFound <- findExecutable "docker"
  dockerTarget <- traverse canonicalizePath dockerFound
  cgroups <- output (docker ["info", "--format", "{{.CgroupDriver}}/v{{.CgroupVersion}}"])
  runsc <- output (cmd "runsc" ["--version"])
  runtimes <- registeredRuntimes
  defaultRuntime <- output (docker ["info", "--format", "{{.DefaultRuntime}}"])
  virtualization <- answered (cmd "systemd-detect-virt" [])
  kvm <- doesPathExist "/dev/kvm"
  pure $
    [ kernelRow kernel
    , dockerRow version
    , snapRow (catMaybes [dockerFound, dockerTarget])
    , cgroupRow cgroups
    , need "runsc" (maybe "not found" (T.takeWhile (/= '\n')) runsc) (isJust runsc)
    ]
      <> runtimeRows runtimes
      <> [ defaultRuntimeRow defaultRuntime
         , note "virtualization" (virtualization <> "; /dev/kvm " <> (if kvm then "present" else "absent"))
         ]

-- | The slice that caps all runs, and the units that restore the firewall
-- after a reboot and run the reaper.
limitRows :: IO [Row]
limitRows = do
  let slice = T.unpack sliceName
  sliceExists <- succeeds (cmd "systemctl" ["cat", slice])
  sliceState <- parseSliceState <$> printed (cmd "systemctl" ["show", slice, "-p", "CPUQuotaPerSecUSec", "-p", "MemoryMax", "-p", "TasksMax"])
  units <- forM ["dfr-sbx-egress.service", "dfr-sbx-reap.timer"] $ \unit -> do
    enabled <- answered (cmd "systemctl" ["is-enabled", T.unpack unit])
    active <- answered (cmd "systemctl" ["is-active", T.unpack unit])
    pure (unitRow unit enabled active)
  pure (sliceRow sliceExists sliceState : units)

-- | The egress network, its firewall rules, the address ranges the
-- sessions use, and published ports.
networkRows :: IO [Row]
networkRows = do
  subnet <- output (docker ["network", "inspect", "-f", "{{range .IPAM.Config}}{{.Subnet}}{{end}}", T.unpack egressNetwork])
  forwardRules <- printed (cmd "iptables" ["-w", "-S", "DOCKER-USER"])
  -- A table that iptables cannot print holds no rule as far as this check
  -- can tell, so the drop rule then counts as absent.
  table <- printed (cmd "iptables" ["-w", "-S"])
  choice <- inputDropSetting
  routes <- printed (cmd "ip" ["-4", "route"])
  ports <- output (docker ["ps", "--format", "{{.Names}} {{.Ports}}"])
  let ours = length (filter matchesBridge (chainRules "DOCKER-USER" forwardRules))
  pure
    [ need ("network " <> egressNetwork) (fromMaybe "absent (dfreview-host setup network)" subnet) (isJust subnet)
    , need "DOCKER-USER rules" (T.pack (show ours) <> " rules for " <> egressBridge) (ours > 0)
    , inputDropRow choice (inputDrop table)
    , routesRow "10.231.0.0/16 free" "10.231." "dfr-sbx-" routes
    , routesRow "10.232.0.0/16 free" "10.232." "dfrln" routes
    , routesRow "10.233.0.0/16 free" "10.233." "dfrlr" routes
    , publishedPortsRow ports
    ]

-- | The two images this installation of the bot names, and the free space
-- where sessions keep their disks.
imageRows :: Root -> IO [Row]
imageRows root = do
  loaded <- loadImages root
  images <- case loaded of
    Left problem -> pure [need "images" problem False]
    Right pinned -> forM [("run", pinnedRun pinned), ("proxy", pinnedProxy pinned)] $ \(name, pin) -> do
      present <- isJust <$> findImage pin
      pure (need ("image " <> name) (pinId pin <> (if present then "" else " is not loaded (dfreview-host setup images)")) present)
  sessions <- sandboxRoot
  folder <- existing sessions
  free <- printed (cmd "df" ["--block-size=1", "--output=avail", folder])
  size <- testDiskGiB . limitsTestEnvironment <$> loadLimits root
  pure (images <> [diskRow sessions size free])

-- | A folder, or the closest folder above it that exists. The folder of
-- sessions is only made by the first session.
existing :: FilePath -> IO FilePath
existing folder = do
  found <- doesPathExist folder
  if found then pure folder else existing (takeDirectory folder)

-- | Which pinned LocalNet versions are on this host. A version that is not
-- pulled does not make the host unfit: a run that needs it says that its
-- LocalNet could not be started.
localnetRows :: Root -> IO [Row]
localnetRows (Root root) = do
  loaded <- try (loadVersions root)
  bundles <- localnetRoot
  case loaded of
    Left (problem :: SomeException) -> pure [note "LocalNet" ("versions.json could not be read: " <> T.pack (show problem))]
    Right versions -> fmap concat . forM (Map.keys (versionsPinned versions)) $ \version -> do
      let images = imagesFile (pinsDir root) version
      pinned <- doesFileExist images
      if not pinned
        then pure []
        else do
          references <- imageRefs <$> TIO.readFile images
          missing <- filterM (\reference -> not <$> succeeds (docker ["image", "inspect", T.unpack reference])) references
          problem <- treeProblem (pinsDir root) bundles version
          pure . (: []) . note ("LocalNet " <> version) $
            if null missing && isNothing problem
              then "pulled"
              else
                "not pulled ("
                  <> T.pack (show (length missing))
                  <> " images missing; dfreview-host localnet pull "
                  <> version
                  <> ")"
