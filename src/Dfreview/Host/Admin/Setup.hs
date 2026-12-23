-- | @dfreview-host setup@: set up the test host one part at a time. Each
-- part can be run again without harm, since what may be the operator's own
-- is kept.
--
-- Docker's daemon is never restarted ("Dfreview.Host.Admin.Daemon"), and
-- firewall rules go into the chain @DOCKER-USER@, and into @INPUT@ only on
-- a host that chose that ("Dfreview.Host.Admin.Egress").
module Dfreview.Host.Admin.Setup
  ( Part (..)
  , setup
  , requireRoot
  ) where

import Control.Monad (forM_, unless)
import Dfreview.Config (Root)
import Dfreview.Host.Admin.Check (checkHost)
import Dfreview.Host.Admin.Egress qualified as Egress
import Dfreview.Host.Admin.Images (buildImages)
import Dfreview.Host.Admin.LocalnetPull (pullPinned)
import Dfreview.Host.Admin.Setup.Gvisor (installRunsc, registerKvm)
import Dfreview.Host.Admin.Setup.Units (installService, installSlice, installUnits)
import System.Exit (exitFailure)
import System.Posix.User (getEffectiveUserID)

-- | The parts of the setup.
data Part
  = -- | Install gVisor and register the runtime @runsc@.
    Runsc
  | -- | Register the KVM variant of the runtime, on bare metal only.
    Kvm
  | -- | Create the slice that caps all runs.
    Slice
  | -- | Create the egress network and its firewall rules. With a choice,
    -- first record whether this host drops what that network sends to the
    -- host itself.
    Network (Maybe Bool)
  | -- | Build both images and load them into Docker. With a file, also
    -- record their ids there.
    Images (Maybe FilePath)
  | -- | Install the units that restore the firewall and run the reaper.
    Units
  | -- | Pull every pinned LocalNet version.
    Localnet
  | -- | Set up the @dfreview-host@ service, its settings and its key.
    Service
  | -- | Every part except 'Service', in order, and then the host check.
    Everything
  deriving stock (Eq, Show)

-- | Install one part of the host's setup.
setup :: Root -> Part -> IO ()
setup root = \case
  Runsc -> installRunsc
  Kvm -> registerKvm
  Slice -> installSlice
  Network choice -> forM_ choice Egress.recordInputDrop >> Egress.up
  Images record -> buildImages root record
  Units -> installUnits root
  Localnet -> pullPinned root
  Service -> installService root
  Everything -> do
    mapM_ (setup root) [Runsc, Kvm, Slice, Network Nothing, Images Nothing, Units, Localnet]
    fit <- checkHost root
    unless fit exitFailure

-- | Stop unless the program runs as root, which every command that changes
-- the host needs.
requireRoot :: IO ()
requireRoot = do
  user <- getEffectiveUserID
  unless (user == 0) (fail "this command changes the host and must be run as root")
