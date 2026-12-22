-- | What the session reads of its proxy's logs.
module Dfreview.Sandbox.Proxy.LogsSpec (spec) where

import Control.Concurrent.Async (wait, withAsync)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Sandbox.Proxy.Logs (accessLogLines, refusedHosts, waitForTlsCheck)
import System.Directory (createFileLink, removeFile, renameFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Proxy.Logs" $ do
  describe "waitForTlsCheck" $
    it "waits until Squid accepts connections with ssl-bump, and not only until it accepts connections" $
      withSystemTempDirectory "proxy-log" $ \dir -> do
        let bumped = "2026/12/22 19:48:08| Accepting SSL bumped HTTP Socket connections at conn3 local=10.231.77.2:3128 remote=[::] FD 13 flags=9\n"
        TIO.writeFile (dir </> "cache.log") (T.replace "SSL bumped " "" bumped)
        TIO.writeFile (dir </> "next.log") bumped
        withAsync (waitForTlsCheck dir) $ \waiting -> do
          timeout 300_000 (wait waiting) `shouldReturn` Nothing
          renameFile (dir </> "next.log") (dir </> "cache.log")
          timeout 10_000_000 (wait waiting) `shouldReturn` Just ()

  describe "refusedHosts" $
    it "names the hosts of denied requests and of tunnels closed for their TLS name, each once" $
      refusedHosts
        [ "1767268800.000 10.200.1.5 CONNECT registry.npmjs.org:443 200 TCP_TUNNEL 5120 900 120 104.16.0.35 splice registry.npmjs.org"
        , "1767268801.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - -"
        , "1767268802.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - -"
        , "1767268803.000 10.200.1.5 CONNECT registry.npmjs.org:443 200 TCP_TUNNEL 0 300 4 104.16.0.35 terminate other.example.net"
        , "1767268804.000 10.200.1.5 GET http://plain.example.org/simple/ 403 TCP_DENIED 3900 200 1 - - -"
        , "1767268805.000 10.200.1.5 CONNECT [2001:db8::1]:443 403 TCP_DENIED 3900 200 1 - - -"
        ]
        `shouldBe` ["2001:db8::1", "evil.example.com", "other.example.net", "plain.example.org"]

  describe "accessLogLines" $ do
    it "reads the proxy's access log, and no file that a link in its place points to" $
      withSystemTempDirectory "proxy-log" $ \dir -> do
        TIO.writeFile (dir </> "elsewhere") denied
        createFileLink (dir </> "elsewhere") (dir </> "access.log")
        accessLogLines dir 0 `shouldReturn` []
        removeFile (dir </> "access.log")
        TIO.writeFile (dir </> "access.log") denied
        accessLogLines dir 0 `shouldReturn` T.lines denied

    it "reads the log from the given byte on, also past its first 16 MiB" $
      withSystemTempDirectory "proxy-log" $ \dir -> do
        let earlier = T.replicate 200000 denied
            later = "1767268802.000 10.200.1.5 CONNECT other.example.net:443 403 TCP_DENIED 3900 200 1 - - -\n"
        TIO.writeFile (dir </> "access.log") (earlier <> later)
        accessLogLines dir (toInteger (T.length earlier)) `shouldReturn` T.lines later

    it "reads the log with U+FFFD in place of a byte that is not UTF-8" $
      withSystemTempDirectory "proxy-log" $ \dir -> do
        BS.writeFile (dir </> "access.log") "1767268801.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - \xff\n"
        accessLogLines dir 0
          `shouldReturn` ["1767268801.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - \xfffd"]

-- | A line of the access log for a request the proxy denied.
denied :: Text
denied = "1767268801.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - -\n"
