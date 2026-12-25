-- | What a session has used of the limits that hold for all of its runs
-- together: the CPU time of its containers, and its downloads, which
-- "Dfreview.Sandbox.Proxy.Logs" counts. "Dfreview.Sandbox.Session.Run" looks
-- at both before each phase, and starts no phase once a limit is reached.
module Dfreview.Sandbox.Session.Usage
  ( cpuUsage
  , sliceCpu
  , limitReached
  ) where

import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config.Limits (TestLimits (..))
import Dfreview.Process (cmd)
import Dfreview.Sandbox.Docker (Commands (..))
import Dfreview.Sandbox.Names (sliceName)
import Dfreview.Text (plural)
import Text.Read (readMaybe)

-- | The CPU time in microseconds that the text of a cgroup's @cpu.stat@
-- gives, or 'Nothing' when it gives none. The kernel counts everything that
-- ran in the cgroup or below it since the cgroup was made, also what has
-- ended.
cpuUsage :: Text -> Maybe Integer
cpuUsage text = listToMaybe (mapMaybe (T.stripPrefix "usage_usec ") (T.lines text)) >>= readMaybe . T.unpack

-- | 'cpuUsage' of the slice that every container of a session runs in: its
-- runs', its proxy's and its LocalNet's. The host runs one review at a
-- time, so what this grows by while its session is open is that session's,
-- and that of a LocalNet that @dfreview-host localnet open@ holds up
-- meanwhile. 'Nothing' when the host does not show it. It is read with
-- @cat@, as one of the session's 'Commands', so that the specs can answer
-- for the kernel.
sliceCpu :: Commands -> IO (Maybe Integer)
sliceCpu commands = (>>= cpuUsage) <$> commandsOutput commands (cmd "cat" ["/sys/fs/cgroup/" <> T.unpack sliceName <> "/cpu.stat"])

-- | The limit that a session has reached, in the words that say why its next
-- phase does not start, or 'Nothing' when it has reached none. It is given
-- the CPU time in microseconds that the session's containers have used, and
-- the bytes that its runs have downloaded. CPU time that cannot be read
-- reaches no limit: a review does not stop for a number that its host does
-- not show.
limitReached :: TestLimits -> Maybe Integer -> Integer -> Maybe Text
limitReached limits cpu downloaded
  | maybe False (>= limitMicroseconds) cpu = Just (limitOf (plural minutes "minute" <> " of CPU time"))
  | downloaded >= limitBytes = Just (limitOf (T.pack (show gib) <> " GiB of downloads"))
  | otherwise = Nothing
  where
    minutes = testCpuMinutes limits
    gib = testDownloadGiB limits
    limitMicroseconds = toInteger minutes * 60_000_000
    limitBytes = toInteger gib * 1024 * 1024 * 1024
    limitOf amount = "the test environment's limit of " <> amount <> " for one review was reached"
