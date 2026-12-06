-- | The egress network of the test host: the one Docker network with a
-- route to the internet, which only session proxies join, and the firewall
-- rules that confine it ("Dfreview.Host.Admin.Iptables").
--
-- The rules do not survive a reboot. The systemd unit
-- @dfr-sbx-egress.service@ runs 'up' each time Docker starts, and 'up' can
-- be run any number of times.
--
-- One more rule is the host's choice, recorded in
-- @\/etc\/dfreview\/egress.env@ as @DFREVIEW_EGRESS_INPUT_DROP@. With @1@,
-- 'up' puts a rule first in the @INPUT@ chain that drops what the egress
-- bridge sends to the host itself. With @0@, for a host whose owner allows
-- no rule outside @DOCKER-USER@, 'up' removes that rule. With no setting,
-- 'up' leaves @INPUT@ alone.
module Dfreview.Host.Admin.Egress
  ( up
  , down
  , apply
  , remove
  , inputDropUp
  , inputDropDown
  , showState
  , egressNetworkArgs
  , inputDropSetting
  , recordInputDrop
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM_, unless, void, when)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Host.Admin.EnvFile (egressSettingsFile, makeSettingsDir, readSetting, withSetting)
import Dfreview.Host.Admin.Iptables (Rule, chainRules, egressRules, inputDropRule, matchesBridge, rulesInPlace)
import Dfreview.Process (Cmd, cmd, must, output, succeeds)
import Dfreview.Sandbox.Names (defaultEgressSubnet, egressBridge, egressNetwork, ownerLabel, resolvers)
import System.Environment (lookupEnv)

-- | An @iptables@ command. @-w@ makes it wait for the lock when Docker is
-- changing rules at the same moment.
iptables :: [Text] -> Cmd
iptables args = cmd "iptables" ("-w" : map T.unpack args)

docker :: [Text] -> Cmd
docker = cmd "docker" . map T.unpack

-- | The arguments of @docker network create@ for the egress network.
-- Containers on it cannot talk to each other (@enable_icc=false@), so one
-- session's proxy cannot reach another's.
egressNetworkArgs :: Text -> [Text]
egressNetworkArgs subnet =
  [ "network"
  , "create"
  , "--driver"
  , "bridge"
  , "--subnet"
  , subnet
  , "--opt"
  , "com.docker.network.bridge.name=" <> egressBridge
  , "--opt"
  , "com.docker.network.bridge.enable_icc=false"
  , "--label"
  , ownerLabel
  , "--label"
  , "dfreview.role=egress"
  , egressNetwork
  ]

-- | The subnet of the egress network: @DFREVIEW_EGRESS_SUBNET@, or
-- 10.231.0.0\/24.
egressSubnet :: IO Text
egressSubnet = do
  named <- lookupEnv "DFREVIEW_EGRESS_SUBNET"
  let subnet = maybe defaultEgressSubnet T.pack named
  if not (T.null subnet) && T.all (`elem` ("0123456789./" :: String)) subnet
    then pure subnet
    else fail "DFREVIEW_EGRESS_SUBNET must be an IPv4 subnet such as 10.231.0.0/24"

-- | 'apply', and then print the result.
up :: IO ()
up = apply >> showState

-- | Create the egress network if it is not there, put its rules first in
-- @DOCKER-USER@, and apply the host's choice for @INPUT@.
--
-- When the rules are in place already, they are not touched. Otherwise
-- the old ones are removed and the current ones inserted, and for that
-- moment the bridge is not confined; this happens when Docker starts,
-- before any session, or when the rules themselves have changed.
apply :: IO ()
apply = do
  exists <- succeeds (docker ["network", "inspect", egressNetwork])
  unless exists $ do
    subnet <- egressSubnet
    void (must (docker (egressNetworkArgs subnet)))
  wanted <- egressRules <$> resolvers
  listing <- must (iptables ["-S", "DOCKER-USER"])
  unless (rulesInPlace wanted (chainRules "DOCKER-USER" listing)) $ do
    removeRules
    forM_ (zip [1 :: Int ..] wanted) $ \(position, rule) ->
      must (iptables (["-I", "DOCKER-USER", T.pack (show position)] <> rule))
  choice <- inputDropSetting
  case choice of
    Just True -> inputDropUp
    Just False -> inputDropDown
    Nothing -> pure ()

-- | 'remove', and then say so.
down :: IO ()
down = do
  remove
  TIO.putStrLn ("removed " <> egressNetwork <> " and its rules")

-- | Remove the rules and the network.
remove :: IO ()
remove = do
  removeRules
  inputDropDown
  exists <- succeeds (docker ["network", "inspect", egressNetwork])
  when exists (void (must (docker ["network", "rm", egressNetwork])))

-- | Print the network and the rules that match its bridge.
showState :: IO ()
showState = do
  network <- output (docker ["network", "inspect", "-f", "{{.Name}} {{range .IPAM.Config}}{{.Subnet}}{{end}} internal={{.Internal}}", egressNetwork])
  TIO.putStrLn (fromMaybe (egressNetwork <> ": absent") network)
  forwarded <- ownRules "DOCKER-USER"
  printRules ("no DOCKER-USER rules for " <> egressBridge) "DOCKER-USER" forwarded
  input <- ownRules "INPUT"
  printRules ("no INPUT rule for " <> egressBridge) "INPUT" input
  where
    printRules none chain rules
      | null rules = TIO.putStrLn none
      | otherwise = forM_ rules (\rule -> TIO.putStrLn (T.unwords (chain : rule)))

-- | The rules of a chain that match the egress bridge. A chain that cannot
-- be listed has none.
ownRules :: Text -> IO [Rule]
ownRules chain = do
  listing <- output (iptables ["-S", chain])
  pure (filter matchesBridge (chainRules chain (fromMaybe "" listing)))

-- | Delete every rule of @DOCKER-USER@ that matches the egress bridge,
-- wherever it stands in the chain.
removeRules :: IO ()
removeRules = do
  rules <- ownRules "DOCKER-USER"
  forM_ rules (\rule -> must (iptables (["-D", "DOCKER-USER"] <> rule)))

-- | Delete every copy of the drop rule from @INPUT@.
inputDropDown :: IO ()
inputDropDown = go (100 :: Int)
  where
    go 0 = fail "the INPUT rule for the egress bridge could not be removed"
    go attempts = do
      present <- succeeds (iptables (["-C", "INPUT"] <> inputDropRule))
      when present $ do
        void (must (iptables (["-D", "INPUT"] <> inputDropRule)))
        go (attempts - 1)

-- | Put the drop rule first in @INPUT@, before any rule that could accept
-- the bridge's traffic. When it is first already, nothing changes.
inputDropUp :: IO ()
inputDropUp = do
  listing <- must (iptables ["-S", "INPUT"])
  unless (take 1 (chainRules "INPUT" listing) == [inputDropRule]) $ do
    inputDropDown
    void (must (iptables (["-I", "INPUT", "1"] <> inputDropRule)))

-- | The host's recorded choice for the @INPUT@ rule, if it has made one.
inputDropSetting :: IO (Maybe Bool)
inputDropSetting = do
  value <- readSetting egressSettingsFile "DFREVIEW_EGRESS_INPUT_DROP"
  pure $ case value of
    Just "1" -> Just True
    Just "0" -> Just False
    _ -> Nothing

-- | Record the host's choice, where 'up' reads it now and after each
-- reboot.
recordInputDrop :: Bool -> IO ()
recordInputDrop choice = do
  makeSettingsDir
  existing <- try (TIO.readFile egressSettingsFile)
  let text = either (\(_ :: IOException) -> "") id existing
      value = if choice then "1" else "0"
  TIO.writeFile egressSettingsFile (withSetting "DFREVIEW_EGRESS_INPUT_DROP" value text)
  TIO.putStrLn ("recorded DFREVIEW_EGRESS_INPUT_DROP=" <> value <> " in " <> T.pack egressSettingsFile)
