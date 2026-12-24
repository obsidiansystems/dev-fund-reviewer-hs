-- | What the session reads of its proxy's logs.
module Dfreview.Sandbox.Proxy.LogsSpec (spec) where

import Control.Concurrent.Async (wait, withAsync)
import Control.Monad (forM_)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Sandbox.Proxy.Logs (accessLogLines, accessLogSize, refusedHosts, waitForTlsCheck)
import System.Directory (createFileLink, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (createNamedPipe)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Proxy.Logs" $ do
  describe "refusedHosts" $ do
    it "names the hosts of denied requests and of tunnels closed for their TLS name, each once" $
      refusedHosts accessLog
        `shouldBe` ["1.1.1.1", "http://neverssl.example.org", "other.example.org", "registry.example.org"]

    it "names a host in lower case, an IPv6 address without its brackets, and nothing for a tunnel with no TLS name" $
      refusedHosts
        [ "1797968888.508 10.231.77.1 CONNECT Registry.Example.org:443 200 TCP_DENIED 0 131 28 - bump Registry.Example.org"
        , "1797968888.524 10.231.77.1 CONNECT registry.npmjs.org:443 200 NONE_NONE 0 127 3 - terminate Other.Example.org"
        , "1797968888.524 10.231.77.1 CONNECT registry.npmjs.org:443 200 NONE_NONE 0 127 3 - terminate -"
        , "1797968888.577 10.231.77.1 GET https://[2001:db8::1]/ 403 NONE_NONE 3347 70 0 - - -"
        ]
        `shouldBe` ["2001:db8::1", "other.example.org", "registry.example.org"]

  around (withSystemTempDirectory "proxy-log") $ do
    describe "waitForTlsCheck" $
      it "waits until Squid accepts connections with ssl-bump, and not only until it accepts connections" $ \dir -> do
        let bumped = "2026/12/22 19:48:08| Accepting SSL bumped HTTP Socket connections at conn3 local=10.231.77.2:3128 remote=[::] FD 13 flags=9\n"
        TIO.writeFile (dir </> "cache.log") (T.replace "SSL bumped " "" bumped)
        TIO.writeFile (dir </> "next.log") bumped
        withAsync (waitForTlsCheck dir) $ \waiting -> do
          timeout 300_000 (wait waiting) `shouldReturn` Nothing
          renameFile (dir </> "next.log") (dir </> "cache.log")
          timeout 10_000_000 (wait waiting) `shouldReturn` Just ()

    describe "accessLogSize" $
      it "is the log's size in bytes, and 0 when there is no log or a link or a pipe stands in its place" $ \dir -> do
        accessLogSize dir `shouldReturn` 0
        withLinkThenPipe dir (accessLogSize dir `shouldReturn` 0)
        TIO.writeFile (dir </> "access.log") "a line\n"
        accessLogSize dir `shouldReturn` 7

    describe "accessLogLines" $ do
      it "reads the proxy's access log, and gives no lines when there is no log or a link or a pipe stands in its place" $ \dir -> do
        accessLogLines dir 0 `shouldReturn` []
        withLinkThenPipe dir (accessLogLines dir 0 `shouldReturn` [])
        TIO.writeFile (dir </> "access.log") (T.unlines accessLog)
        accessLogLines dir 0 `shouldReturn` accessLog

      it "reads at most 16 MiB of the log, from the given byte on" $ \dir -> do
        let earlier = T.replicate 20000 (T.unlines accessLog)
            later = "1797968888.508 10.231.77.1 CONNECT later.example.org:443 200 TCP_DENIED 0 131 28 - bump later.example.org"
        TIO.writeFile (dir </> "access.log") (earlier <> later)
        refusedHosts <$> accessLogLines dir 0 `shouldReturn` refusedHosts accessLog
        accessLogLines dir (toInteger (T.length earlier)) `shouldReturn` [later]

      it "reads the log with U+FFFD in place of a byte that is not UTF-8" $ \dir -> do
        BS.writeFile (dir </> "access.log") "1797968888.524 10.231.77.1 CONNECT registry.npmjs.org:443 200 NONE_NONE 0 127 3 - terminate \xff\n"
        accessLogLines dir 0
          `shouldReturn` ["1797968888.524 10.231.77.1 CONNECT registry.npmjs.org:443 200 NONE_NONE 0 127 3 - terminate \xfffd"]

-- | Make the check twice: with a link to another log in the place of the
-- access log of this folder, and with a pipe there.
withLinkThenPipe :: FilePath -> IO () -> IO ()
withLinkThenPipe dir check = do
  TIO.writeFile elsewhere (T.unlines accessLog)
  forM_ [createFileLink elsewhere logFile, createNamedPipe logFile 0o600] $ \putInPlace ->
    putInPlace >> check >> removeFile logFile
  where
    elsewhere = dir </> "elsewhere"
    logFile = dir </> "access.log"

-- | What the Squid of the proxy's image wrote to its access log for two
-- fetches that it let through, a CONNECT to a host that is not approved, one
-- whose TLS name was another host, a plain request, and a CONNECT to a bare
-- address.
accessLog :: [Text]
accessLog =
  [ "1797968888.144 10.231.77.1 CONNECT registry.npmjs.org:443 200 NONE_NONE 0 127 26 - splice registry.npmjs.org"
  , "1797968888.383 10.231.77.1 CONNECT registry.npmjs.org:443 200 TCP_TUNNEL 5482 814 238 104.16.5.34 splice registry.npmjs.org"
  , "1797968888.416 10.231.77.1 CONNECT static.crates.io:443 200 NONE_NONE 0 123 25 - splice static.crates.io"
  , "1797968888.465 10.231.77.1 CONNECT static.crates.io:443 200 TCP_TUNNEL 65659 806 48 151.101.194.137 splice static.crates.io"
  , "1797968888.508 10.231.77.1 CONNECT registry.example.org:443 200 TCP_DENIED 0 131 28 - bump registry.example.org"
  , "1797968888.524 10.231.77.1 CONNECT registry.npmjs.org:443 200 NONE_NONE 0 127 3 - terminate other.example.org"
  , "1797968888.561 10.231.77.1 GET http://neverssl.example.org/a 403 TCP_DENIED 3376 141 0 - - -"
  , "1797968888.576 10.231.77.1 CONNECT 1.1.1.1:443 200 TCP_DENIED 0 105 4 - bump -"
  , "1797968888.577 10.231.77.1 GET https://1.1.1.1/ 403 NONE_NONE 3347 70 0 - - -"
  ]
