-- | @dfreview-host@: the test host's service, which runs a review's plan
-- and signs its result, the commands that set up, check and clean the
-- machine it runs on, and one that starts a LocalNet for a person to enter.
module Main (main) where

import Control.Exception (IOException, catch)
import Control.Monad (join, unless)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Dfreview.Config (findRoot)
import Dfreview.Host.Admin.Check (checkHost)
import Dfreview.Host.Admin.Cleanup (cleanAll, cleanSessions)
import Dfreview.Host.Admin.Egress qualified as Egress
import Dfreview.Host.Admin.LocalnetOpen qualified as Localnet
import Dfreview.Host.Admin.LocalnetPull qualified as Localnet
import Dfreview.Host.Admin.Reap (reap)
import Dfreview.Host.Admin.Setup (Part (..), requireRoot, setup)
import Dfreview.Host.Config (ensureKey, readHostConfig)
import Dfreview.Host.Server (startHost)
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import Options.Applicative
import System.Exit (exitFailure)
import System.IO (hPutStrLn, hSetEncoding, stderr, stdout)
import System.IO.Error (ioeGetErrorString, isUserError)

main :: IO ()
main = do
  -- Read and write text as UTF-8 whatever the locale says: a run's log
  -- holds what the delivery printed, which an ASCII locale cannot write.
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8
  join (customExecParser (prefs showHelpOnEmpty) (info (commands <**> helper) description)) `catch` failed
  where
    description = progDesc "The test host of the Milestone Review Bot. With no command, it runs the service."
    -- a step that could not be done says why in one line
    failed :: IOException -> IO ()
    failed problem = do
      hPutStrLn stderr ("dfreview-host: " <> (if isUserError problem then ioeGetErrorString problem else show problem))
      exitFailure

-- | The service when no command is given, or one of the host's commands.
commands :: Parser (IO ())
commands = fromMaybe serve <$> optional (hsubparser (mconcat subcommands))
  where
    serve = readHostConfig >>= startHost
    subcommands =
      [ sub "keygen" "Make a signing key, or read an existing one, and print its entry for config/test-host.json" keygen
      , sub "check" "Inspect the host and say what is missing; changes nothing" (pure check)
      , sub "setup" "Set up one part of the host" (asRoot . setup' <$> hsubparser (mconcat parts))
      , sub "network" "The egress network and its firewall rules" (asRoot <$> hsubparser (mconcat network))
      , sub "reap" "Remove what sessions past their deadline left behind" (reapCommand <$> dryRun)
      , sub "cleanup" "Remove what the test environment put on the host" (asRoot <$> hsubparser (mconcat cleanup))
      , sub "localnet" "Pull, pin or open a Splice LocalNet version" (asRoot <$> hsubparser (mconcat localnet))
      ]
    keygen = (\path -> ensureKey path >>= TIO.putStrLn) <$> strArgument (metavar "FILE" <> help "Where the secret key is, or will be")
    check = do
      root <- findRoot
      fit <- checkHost root
      unless fit exitFailure
    setup' part = findRoot >>= (`setup` part)
    dryRun = switch (long "dry-run" <> help "Only print what would be removed")
    -- a dry run changes nothing, so it does not need root
    reapCommand dry = if dry then reap True else asRoot (reap False)

-- | One command with its description.
sub :: String -> String -> Parser a -> Mod CommandFields a
sub name about parser = command name (info parser (progDesc about))

asRoot :: IO () -> IO ()
asRoot change = requireRoot >> change

-- | The parts of @dfreview-host setup@.
parts :: [Mod CommandFields Part]
parts =
  [ sub "runsc" "Install gVisor from its dated apt release, hold the package, and register the runtime runsc" (pure Runsc)
  , sub "kvm" "Register the runtime runsc-dfr-kvm (bare metal with /dev/kvm only)" (pure Kvm)
  , sub "slice" "Create dfreview.slice, the CPU and memory limit of all runs together" (pure Slice)
  , sub "network" "Create the egress network and its firewall rules" (Network <$> optional inputDrop)
  , sub "images" "Build both container images with Nix and load them into Docker" (Images <$> optional record)
  , sub "units" "Install the units that restore the firewall after a reboot and run the reaper" (pure Units)
  , sub "localnet" "Pull every pinned LocalNet version" (pure Localnet)
  , sub "service" "Set up the dfreview-host service: its settings, its key and its unit; starts nothing" (pure Service)
  , sub "all" "Every part except service, in order, and then check" (pure Everything)
  ]
  where
    inputDrop =
      option
        (eitherReader readChoice)
        ( long "input-drop"
            <> metavar "0|1"
            <> help "Record this host's choice: 1 drops what the egress network sends to the host itself, 0 leaves the INPUT chain alone"
        )
    readChoice = \case
      "1" -> Right True
      "0" -> Right False
      _ -> Left "expected 0 or 1"
    record = strOption (long "record" <> metavar "FILE" <> help "Also write the image ids to this file, the sandbox/images.json of a checkout")

network :: [Mod CommandFields (IO ())]
network =
  [ sub "up" "Create the network if needed and apply the rules again" (pure Egress.up)
  , sub "down" "Remove the rules and the network" (pure Egress.down)
  , sub "show" "Print the network and the rules" (pure Egress.showState)
  ]

cleanup :: [Mod CommandFields (IO ())]
cleanup =
  [ sub "sessions" "Remove every session's containers, networks and folders now" (pure cleanSessions)
  , sub "all" "Also remove the units, the egress network, the images and the folder of sessions" (pure cleanAll)
  ]

localnet :: [Mod CommandFields (IO ())]
localnet =
  [ sub "pull" "Pull a pinned version: its compose tree and its images by digest" ((\wanted -> findRoot >>= (`Localnet.pull` wanted)) <$> version)
  , sub "pin" "Pin a new version: write its checksum list and image digests into a checkout" (Localnet.pin <$> checkout <*> version)
  , sub "open" "Start a pulled version as a review does, for a person to enter, and remove it at the end" (open <$> stay <*> version)
  ]
  where
    open minutes wanted = findRoot >>= \root -> Localnet.open root minutes wanted
    version :: Parser Text
    version = strArgument (metavar "VERSION" <> help "A Splice version, such as 0.9.3")
    stay = option auto (long "minutes" <> metavar "N" <> value 60 <> showDefault <> help "How long it stays up")
    checkout = strOption (long "checkout" <> metavar "DIR" <> help "A checkout of the bot's repository, whose sandbox/localnet/ gets the pin files")
