-- | Installing gVisor on the test host and registering it with Docker as
-- a container runtime.
--
-- gVisor's program, @runsc@, comes from gVisor's own apt repository, from
-- a release named by its date, and the package is held so that an upgrade
-- of the host does not change it unnoticed.
module Dfreview.Host.Admin.Setup.Gvisor
  ( gvisorSuite
  , aptSource
  , kvmRuntime
  , installRunsc
  , registerKvm
  ) where

import Data.Aeson (object, (.=))
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Host.Admin.Daemon
import Dfreview.Http (Response (..), httpGet, newHttp)
import Dfreview.Process (Finished (..), cmd, inherit, must, run)
import System.Directory (doesPathExist, findExecutable)

-- | The dated gVisor release that is installed.
gvisorSuite :: Text
gvisorSuite = "20261026"

-- | Where apt keeps the key that gVisor's packages are signed with. The
-- key is stored as text, which apt accepts for a file ending in @.asc@.
keyringFile :: FilePath
keyringFile = "/usr/share/keyrings/gvisor-archive-keyring.asc"

-- | The line that tells apt about gVisor's repository for one CPU
-- architecture. Only packages signed with gVisor's key are accepted from
-- it.
aptSource :: Text -> Text -> Text
aptSource architecture suite =
  "deb [arch="
    <> architecture
    <> " signed-by="
    <> T.pack keyringFile
    <> "] https://storage.googleapis.com/gvisor/releases "
    <> suite
    <> " main\n"

-- | Install @runsc@ unless it is installed already, and make sure Docker
-- knows the runtime @runsc@.
--
-- When Docker's settings file exists, the package's own install script
-- registers the runtime and reloads Docker. The settings are therefore
-- backed up first, and afterwards Docker and the host's other containers
-- are checked to be untouched.
installRunsc :: IO ()
installRunsc = do
  installed <- findExecutable "runsc"
  case installed of
    Just _ -> do
      version <- must (cmd "runsc" ["--version"])
      TIO.putStrLn ("runsc is installed already: " <> T.takeWhile (/= '\n') version)
    Nothing -> do
      inherit (cmd "apt-get" ["update"])
      inherit (cmd "apt-get" ["install", "-y", "ca-certificates"])
      fetchKey
      architecture <- must (cmd "dpkg" ["--print-architecture"])
      TIO.writeFile "/etc/apt/sources.list.d/gvisor.list" (aptSource architecture gvisorSuite)
      inherit (cmd "apt-get" ["update"])
      backupDaemonJson
      before <- dockerSnapshot
      inherit (cmd "apt-get" ["install", "-y", "runsc"])
      inherit (cmd "apt-mark" ["hold", "runsc"])
      dockerUnchanged before
      inherit (cmd "runsc" ["--version"])
  runtimes <- registeredRuntimes
  if maybe False ("runsc" `elem`) runtimes
    then putStrLn "the runtime runsc is registered"
    else do
      path <- runscPath
      editDaemonJson (withRuntime "runsc" (object ["path" .= path]))

-- | Download gVisor's signing key over HTTPS.
fetchKey :: IO ()
fetchKey = do
  http <- newHttp 1_000_000
  answer <- httpGet http "https://gvisor.dev/archive.key"
  case answer of
    Right response
      | responseStatus response == 200 && not (responseCut response) ->
          BS.writeFile keyringFile (responseBody response)
    Right response -> fail ("gVisor's signing key: HTTP " <> show (responseStatus response))
    Left problem -> fail ("gVisor's signing key: " <> T.unpack problem)

runscPath :: IO FilePath
runscPath = findExecutable "runsc" >>= maybe (fail "runsc is not installed") pure

-- | The name of the optional runtime that runs gVisor on KVM.
kvmRuntime :: Text
kvmRuntime = "runsc-dfr-kvm"

-- | Register 'kvmRuntime' on a machine that is not itself virtual and has
-- @\/dev\/kvm@. On such a machine gVisor's KVM platform is faster than its
-- default: on FTP's test host a build with tests took about 27 seconds
-- instead of about 39. Elsewhere this does nothing.
registerKvm :: IO ()
registerKvm = do
  virtualization <- T.strip . finishedOut <$> run (cmd "systemd-detect-virt" [])
  kvm <- doesPathExist "/dev/kvm"
  if virtualization == "none" && kvm
    then do
      path <- runscPath
      editDaemonJson (withRuntime kvmRuntime (object ["path" .= path, "runtimeArgs" .= ["--platform=kvm" :: Text]]))
      TIO.putStrLn ("to use it, set DFREVIEW_RUNTIME=" <> kvmRuntime <> " in /etc/dfreview/host.env")
    else putStrLn "not bare metal with /dev/kvm: the runtime runsc and its default platform stay in use"
