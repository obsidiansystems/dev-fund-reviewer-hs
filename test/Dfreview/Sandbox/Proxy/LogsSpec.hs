-- | What the session reads of its proxy's logs.
module Dfreview.Sandbox.Proxy.LogsSpec (spec) where

import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Sandbox.Proxy.Logs (accessLogLines, refusedHosts, tlsRefusal)
import System.Directory (createFileLink, removeFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Proxy.Logs" $ do
  describe "tlsRefusal" $ do
    it "lets the proxy be used once Squid accepts connections with ssl-bump" $
      tlsRefusal "2026/12/12 17:21:39| Accepting SSL bumped HTTP Socket connections at conn3 local=10.231.129.2:3128 remote=[::] FD 10 flags=9\n"
        `shouldBe` Nothing

    it "refuses a proxy that did not start or does not check TLS names, with the line of Squid's log that shows why" $ do
      tlsRefusal
        ( T.unlines
            [ "2026/12/12 17:21:39| Will not bump SSL at http_port 10.231.129.2:3128 due to TLS initialization failure."
            , "2026/12/12 17:21:39| Accepting HTTP Socket connections at conn3 local=10.231.129.2:3128 remote=[::] FD 10 flags=9"
            ]
        )
        `shouldBe` Just "the proxy cannot check TLS names: Will not bump SSL at http_port 10.231.129.2:3128 due to TLS initialization failure."
      tlsRefusal "2026/12/12 17:21:39| FATAL: Unable to open configuration file: /etc/dfreview/squid/squid.conf: (2) No such file or directory\n"
        `shouldBe` Just "the proxy did not start: FATAL: Unable to open configuration file: /etc/dfreview/squid/squid.conf: (2) No such file or directory"
      tlsRefusal "" `shouldBe` Just "the proxy did not start: Squid did not say why"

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
