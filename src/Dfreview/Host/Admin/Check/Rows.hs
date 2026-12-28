-- | The lines of the host check, one for each thing the test environment
-- needs from its host. Every function here is pure: it is given what a
-- command printed and says what that means.
module Dfreview.Host.Admin.Check.Rows
  ( Verdict (..)
  , Row (..)
  , need
  , note
  , renderRow
  , ready

    -- * Versions
  , versionAtLeast
  , kernelRow
  , dockerRow
  , snapRow

    -- * Docker's setup
  , cgroupRow
  , runtimeRows
  , defaultRuntimeRow
  , unitRow
  , sliceRow

    -- * Networks
  , inputDropRow
  , routesRow
  , publishedPortsRow

    -- * The disk
  , diskRow
  ) where

import Data.Char (isDigit)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Host.Admin.Iptables (InputDrop (..))
import Dfreview.Host.Admin.Slice (SliceState, sliceReport, wantedLimits)
import Dfreview.Sandbox.Names (ownedPrefix)
import System.FilePath (splitDirectories)
import Text.Read (readMaybe)

-- | What a line means for the host.
data Verdict
  = -- | The host has what is needed.
    Good
  | -- | Something is missing; the host is not ready.
    Bad
  | -- | For information only.
    Note
  deriving stock (Eq, Show)

-- | One line of the check.
data Row = Row
  { rowName :: Text
  , rowText :: Text
  , rowVerdict :: Verdict
  }
  deriving stock (Eq, Show)

-- | A line about something the host must have.
need :: Text -> Text -> Bool -> Row
need name text ok = Row{rowName = name, rowText = text, rowVerdict = if ok then Good else Bad}

-- | A line that informs and never fails the check.
note :: Text -> Text -> Row
note name text = Row{rowName = name, rowText = text, rowVerdict = Note}

-- | A line as it is printed: a mark, the name in a column, and the text.
renderRow :: Row -> Text
renderRow row = mark <> " " <> T.justifyLeft 28 ' ' (rowName row) <> " " <> rowText row
  where
    mark = case rowVerdict row of
      Good -> "ok  "
      Bad -> "MISS"
      Note -> "    "

-- | The host is ready when no line is 'Bad'.
ready :: [Row] -> Bool
ready = all ((/= Bad) . rowVerdict)

-- | Whether a version, such as @6.17.0-42-generic@, is at least the given
-- one. Only the leading numbers separated by dots are compared.
versionAtLeast :: [Int] -> Text -> Bool
versionAtLeast wanted text = not (null numbers) && padded numbers >= padded wanted
  where
    numbers = mapMaybe (readMaybe . T.unpack) (takeWhile numeric (T.splitOn "." leading))
    leading = T.takeWhile (\c -> isDigit c || c == '.') text
    numeric part = not (T.null part) && T.all isDigit part
    padded list = take width (list <> repeat 0)
    width = max (length numbers) (length wanted)

-- | The kernel's version, which must be 5.6 or newer for gVisor.
kernelRow :: Text -> Row
kernelRow version = need "kernel" (version <> " (gVisor needs 5.6 or newer)") (versionAtLeast [5, 6] version)

-- | Docker 26.0.0 is the first release in which containers on an internal
-- network cannot leak DNS queries to the outside (GHSA-mq39-4gv4-mvpx).
dockerRow :: Maybe Text -> Row
dockerRow version =
  need "docker" (fromMaybe "not found" version <> " (26.0 or newer)") (maybe False (versionAtLeast [26, 0, 0]) version)

-- | A Docker that is installed as a snap is confined and cannot mount the
-- folders a session uses, so it is not supported. A snap's programs are
-- under @\/snap\/@, as links to the program @snap@. The input is the path
-- where @docker@ was found and the path that the link leads to.
snapRow :: [FilePath] -> Row
snapRow paths = need "docker not the snap" (if snap then "installed as a snap, which is not supported" else "ok") (not snap)
  where
    snap = any (elem "snap" . splitDirectories) paths

-- | Docker must use systemd's cgroups, version 2, for the slice's limits
-- to hold.
cgroupRow :: Maybe Text -> Row
cgroupRow found = need "cgroups" (fromMaybe "unknown" found <> " (systemd/v2)") (found == Just "systemd/v2")

-- | The gVisor runtime must be registered under the exact name @runsc@.
-- The KVM variant is optional.
runtimeRows :: Maybe [Text] -> [Row]
runtimeRows runtimes =
  [ need "runtime runsc" (if null names then "none registered" else T.unwords names) ("runsc" `elem` names)
  , note "runtime runsc-dfr-kvm" $
      if "runsc-dfr-kvm" `elem` names
        then "registered"
        else "absent (optional; set DFREVIEW_RUNTIME to use it)"
  ]
  where
    names = fromMaybe [] runtimes

-- | The host's other containers, and LocalNet's, run under Docker's
-- default runtime, which must stay @runc@. gVisor is asked for by name.
defaultRuntimeRow :: Maybe Text -> Row
defaultRuntimeRow found =
  need "default runtime" (fromMaybe "unknown" found <> " (runc: gVisor is asked for by name)") (found == Just "runc")

-- | A systemd unit that must be enabled and running, given what
-- @systemctl is-enabled@ and @systemctl is-active@ print.
unitRow :: Text -> Text -> Text -> Row
unitRow unit enabled active =
  need ("unit " <> unit) (orElse "not installed" enabled <> ", " <> orElse "inactive" active <> hint) ok
  where
    ok = enabled == "enabled" && active == "active"
    hint = if ok then "" else " (dfreview-host setup units)"
    orElse fallback text = if T.null text then fallback else text

-- | The slice all runs share: it must exist and every limit must be set.
sliceRow :: Bool -> SliceState -> Row
sliceRow unitExists state = need "dfreview.slice" text (unitExists && limitsOk)
  where
    (limitsOk, limits) = sliceReport wantedLimits state
    text = if unitExists then limits else "no unit (dfreview-host setup slice); " <> limits

-- | The rule that drops what the egress bridge sends to the host itself,
-- judged by the host's recorded choice. A host that has not chosen is not
-- ready.
inputDropRow :: Maybe Bool -> InputDrop -> Row
inputDropRow choice state = case choice of
  Just True -> need name found (state == DropFirst)
  Just False ->
    note name $
      if state == DropAbsent
        then "left out, as this host chose (DFREVIEW_EGRESS_INPUT_DROP=0)"
        else "present, although this host chose to leave it out; the next `dfreview-host network up` removes it"
  Nothing ->
    need name (found <> "; this host has not chosen: `dfreview-host setup network --input-drop 1` sets the rule now and after each reboot, `--input-drop 0` leaves INPUT alone") False
  where
    name = "INPUT drop for dfr-sbx-e"
    found = case state of
      DropAbsent -> "absent"
      DropFirst -> "set, before every INPUT rule that could accept the bridge's traffic"
      DropAfter n -> "set, but after " <> T.pack (show n) <> " INPUT rule(s) that could accept the bridge's traffic (`dfreview-host network up` puts it first)"

-- | An address range must be used by our bridges alone. The input is what
-- @ip -4 route@ prints; a route within the range through a device with
-- another name is a conflict.
routesRow :: Text -> Text -> Text -> Text -> Row
routesRow name prefix device routes = need name (if null conflicts then "yes" else T.intercalate "; " conflicts) (null conflicts)
  where
    conflicts = take 3 [line | line <- T.lines routes, conflict (T.words line)]
    conflict = \case
      destination : _ : via : _ -> T.isPrefixOf prefix destination && not (T.isPrefixOf device via)
      _ -> False

-- | No container of ours may publish a port on the host. The input is the
-- output of @docker ps --format '{{.Names}} {{.Ports}}'@, where a published
-- port is shown with an arrow; 'Nothing' when Docker did not answer, which
-- is not the same as a list with no port in it.
publishedPortsRow :: Maybe Text -> Row
publishedPortsRow = \case
  Nothing -> need "published ports" "not read: docker ps failed" False
  Just listing ->
    let published = take 3 [line | line <- T.lines listing, T.isPrefixOf ownedPrefix line, T.isInfixOf "->" line]
     in need "published ports" (if null published then "none of a dfr- container" else T.intercalate "; " published) (null published)

-- | The disk under the folder of sessions. A session reserves the whole of
-- its own disk when it starts, so a host with less than that free runs
-- nothing. The input is the size of that disk in GiB, and what
-- @df --block-size=1 --output=avail@ prints: a heading and a number of
-- bytes.
diskRow :: FilePath -> Int -> Text -> Row
diskRow folder size printed =
  need ("free disk (" <> T.pack folder <> ")") (maybe "unknown" gib free <> " (a session takes " <> gib size <> ")") (maybe False (>= size) free)
  where
    free = case mapMaybe (readMaybe . T.unpack) (T.words printed) of
      [bytes] -> Just (bytes `div` 2 ^ (30 :: Int))
      _ -> Nothing
    gib n = T.pack (show n) <> " GiB"
