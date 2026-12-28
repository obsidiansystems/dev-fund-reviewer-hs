-- | The names, labels and addresses the test environment uses on its host.
-- The session that runs a review's builds, the firewall rules, the reaper
-- and the host check all find each other's resources by these, so they are
-- defined once, here.
module Dfreview.Sandbox.Names
  ( -- * A session's identity
    sessionTag
  , sessionDirName
  , isSessionDirName
  , sessionNetwork
  , proxyContainer
  , runContainer
  , localnetProject
  , projectFilter

    -- * Labels
  , Labels (..)
  , labelArgs
  , unixSeconds
  , sessionLabel
  , deadlineLabel
  , roleLabel
  , ownerLabel
  , ownedPrefix

    -- * Networks and addresses
  , egressNetwork
  , egressBridge
  , defaultEgressSubnet
  , sessionBridge
  , sessionSubnet
  , sessionProxyAddress
  , localnetBridge
  , localnetSubnet
  , localnetRunNetwork
  , localnetRunBridge
  , localnetRunSubnet
  , localnetRunRange
  , defaultResolvers
  , resolvers

    -- * The host's resource limit and folders
  , sliceName
  , sandboxRoot
  , defaultSandboxRoot
  , localnetRoot
  ) where

import Data.Char (isDigit, isHexDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Dfreview.Json (sha1Hex)
import System.Environment (lookupEnv)

-- | A short name for a session that Docker accepts in the name of a
-- container or a network: @s@ and 12 hexadecimal characters, made from the
-- session's id.
sessionTag :: Text -> Text
sessionTag sessionId = "s" <> T.take 12 (sha1Hex (TE.encodeUtf8 sessionId))

-- | The folder of one session, under 'sandboxRoot'.
sessionDirName :: Text -> FilePath
sessionDirName tag = T.unpack (ownedPrefix <> "sbx-" <> tag)

-- | Whether a folder name is one 'sessionDirName' makes. The reaper removes
-- nothing from a folder with any other name.
isSessionDirName :: FilePath -> Bool
isSessionDirName name = case T.stripPrefix (ownedPrefix <> "sbx-s") (T.pack name) of
  Just hex -> T.length hex == 12 && T.all isHexDigit hex
  Nothing -> False

-- | The session's internal network, where its proxy and its fetches are.
sessionNetwork :: Text -> Text
sessionNetwork tag = ownedPrefix <> "sbx-" <> tag

-- | The proxy container of a session.
proxyContainer :: Text -> Text
proxyContainer tag = sessionNetwork tag <> "-proxy"

-- | The container of one phase of one run.
runContainer :: Text -> Text -> Text -> Text
runContainer tag runId phase = sessionNetwork tag <> "-" <> runId <> "-" <> phase

-- | The compose project of a session's LocalNet, which is also the name of
-- the LocalNet's own network.
localnetProject :: Text -> Text
localnetProject tag = ownedPrefix <> "ln-" <> tag

-- | The arguments with which @docker ps@ lists the containers of this
-- compose project only.
projectFilter :: Text -> [String]
projectFilter project = ["--filter", "label=com.docker.compose.project=" <> T.unpack project]

-- | Every container and network of the test environment has a name that
-- starts with this. Cleanup removes nothing whose name does not.
ownedPrefix :: Text
ownedPrefix = "dfr-"

-- | What every container and network of a session is labelled with, so
-- that the reaper can find what a crashed session left behind.
data Labels = Labels
  { labelsSession :: Text
  -- ^ The session's tag.
  , labelsDeadline :: UTCTime
  -- ^ When the session must have ended.
  }
  deriving stock (Eq, Show)

sessionLabel, deadlineLabel, roleLabel, ownerLabel :: Text
sessionLabel = "dfreview.session"
deadlineLabel = "dfreview.deadline"
roleLabel = "dfreview.role"
ownerLabel = "dfreview.owner=dfr-sbx"

-- | The @--label@ arguments of a container or a network with the given
-- role. The deadline is written in whole seconds since 1970.
labelArgs :: Labels -> Text -> [String]
labelArgs labels role =
  concat
    [ ["--label", T.unpack (name <> "=" <> value)]
    | (name, value) <-
        [ (sessionLabel, labelsSession labels)
        , (deadlineLabel, unixSeconds (labelsDeadline labels))
        , (roleLabel, role)
        ]
    ]

-- | A time in whole seconds since 1970, as a label or a name holds it.
unixSeconds :: UTCTime -> Text
unixSeconds time = T.pack (show (floor (utcTimeToPOSIXSeconds time) :: Integer))

-- | The one network with a route to the internet. Only session proxies
-- join it, and the firewall rules confine it.
egressNetwork :: Text
egressNetwork = "dfr-sbx-egress"

-- | The Linux bridge of 'egressNetwork'. Every firewall rule of the test
-- environment matches this interface and no other.
egressBridge :: Text
egressBridge = "dfr-sbx-e"

-- | The egress network's subnet when the host sets none.
defaultEgressSubnet :: Text
defaultEgressSubnet = "10.231.0.0/24"

-- | The bridge of the @n@th session network. Interface names are limited
-- to 15 characters, so the number stands in for the session's tag.
sessionBridge :: Int -> Text
sessionBridge n = "dfr-sbx-" <> T.pack (show n)

-- | The subnet of the @n@th session network, for @n@ from 1 to 250.
sessionSubnet :: Int -> Text
sessionSubnet n = "10.231." <> T.pack (show n) <> ".0/24"

-- | The proxy's own address on the @n@th session network.
sessionProxyAddress :: Int -> Text
sessionProxyAddress n = "10.231." <> T.pack (show n) <> ".2"

-- | The bridge interface of the @n@th session's LocalNet network.
localnetBridge :: Int -> Text
localnetBridge n = "dfrln" <> T.pack (show n)

-- | The subnet of the LocalNet of the @n@th session.
localnetSubnet :: Int -> Text
localnetSubnet n = "10.232." <> T.pack (show n) <> ".0/24"

-- | The session's LocalNet run network: where a run that needs a node is,
-- with three of LocalNet's services and nothing else.
localnetRunNetwork :: Text -> Text
localnetRunNetwork tag = sessionNetwork tag <> "-ln"

-- | The bridge interface of the @n@th session's LocalNet run network.
localnetRunBridge :: Int -> Text
localnetRunBridge n = "dfrlr" <> T.pack (show n)

-- | The subnet of the @n@th session's LocalNet run network. LocalNet's
-- services have the addresses .11, .12 and .13 on it.
localnetRunSubnet :: Int -> Text
localnetRunSubnet n = "10.233." <> T.pack (show n) <> ".0/24"

-- | The upper half of 'localnetRunSubnet', from which Docker gives a run
-- its address, so that no run takes the address of a service.
localnetRunRange :: Int -> Text
localnetRunRange n = "10.233." <> T.pack (show n) <> ".128/25"

-- | The DNS resolvers a session proxy may ask. The firewall lets DNS
-- through to these addresses only.
defaultResolvers :: [Text]
defaultResolvers = ["1.1.1.1", "9.9.9.9"]

-- | The resolvers from @DFREVIEW_PROXY_DNS@, separated by spaces, or
-- 'defaultResolvers'. Anything that is not a dotted IPv4 address is
-- refused.
resolvers :: IO [Text]
resolvers = do
  named <- lookupEnv "DFREVIEW_PROXY_DNS"
  let found = maybe defaultResolvers (T.words . T.pack) named
  if not (null found) && all ipv4 found
    then pure found
    else fail "DFREVIEW_PROXY_DNS must be IPv4 addresses separated by spaces"
  where
    ipv4 text = case T.splitOn "." text of
      parts@[_, _, _, _] -> all octet parts
      _ -> False
    octet part = not (T.null part) && T.length part <= 3 && T.all isDigit part

-- | The systemd slice all containers of the test environment run in. Its
-- limits cap what all runs together may use.
sliceName :: Text
sliceName = "dfreview.slice"

-- | Where sessions keep their folders when the host sets nothing else.
defaultSandboxRoot :: FilePath
defaultSandboxRoot = "/srv/dfreview/sandbox/sessions"

-- | Where sessions keep their folders: @DFREVIEW_SANDBOX_DIR@, or
-- 'defaultSandboxRoot'.
sandboxRoot :: IO FilePath
sandboxRoot = fromMaybe defaultSandboxRoot <$> lookupEnv "DFREVIEW_SANDBOX_DIR"

-- | Where the compose trees of the pulled LocalNet versions are:
-- @DFREVIEW_LOCALNET_DIR@, or @\/srv\/dfreview\/localnet\/bundle@.
localnetRoot :: IO FilePath
localnetRoot = fromMaybe "/srv/dfreview/localnet/bundle" <$> lookupEnv "DFREVIEW_LOCALNET_DIR"
