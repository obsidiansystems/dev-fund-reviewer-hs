-- | The proxy's list of allowed hosts, its rendered configuration, and the
-- reading of its access log.
module Dfreview.Sandbox.ProxySpec (spec) where

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Sandbox.Docker (Commands (..))
import Dfreview.Sandbox.Proxy (HostGroups (..), accessLogLines, approvedHosts, refusedHosts, squidConf)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Proxy" $ do
  describe "refusedHosts" $
    it "names the hosts of denied requests and of tunnels closed for their TLS name, each once" $
      refusedHosts
        [ "1767268800.000 10.200.1.5 CONNECT registry.npmjs.org:443 200 TCP_TUNNEL 5120 900 120 104.16.0.35 splice registry.npmjs.org"
        , "1767268801.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - -"
        , "1767268802.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - -"
        , "1767268803.000 10.200.1.5 CONNECT registry.npmjs.org:443 200 TCP_TUNNEL 0 300 4 104.16.0.35 terminate other.example.net"
        ]
        `shouldBe` ["evil.example.com", "other.example.net"]

  it "reads the access log with U+FFFD in place of a byte that is not UTF-8" $
    withSystemTempDirectory "dfreview-proxy" $ \dir -> do
      let docker _ _ _ _ copy = do
            BS.writeFile copy "1767268801.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - \xff\n"
            pure (Just 0, False)
      accessLogLines Commands{commandsDocker = docker, commandsOutput = \_ -> pure Nothing} "dfr-sbx-s0123456789ab-proxy" (dir </> "proxy-access.log")
        `shouldReturn` ["1767268801.000 10.200.1.5 CONNECT evil.example.com:443 403 TCP_DENIED 3900 200 1 - - \xfffd"]

  it "allows exactly the hosts of the groups the runs need" $ do
    approvedHosts hostGroups ["npm"]
      `shouldBe` ["github.com", "registry.npmjs.org"]
    approvedHosts hostGroups ["rust"] `shouldBe` ["index.crates.io"]
    approvedHosts hostGroups [] `shouldBe` []

  it "fills the proxy's own address, the session subnet and the resolvers" $ do
    squidConf template "10.231.4.2" "10.231.4.0/24" "9.9.9.9"
      `shouldBe` "http_port 10.231.4.2:3128\nacl run_net src 10.231.4.0/24\ndns_nameservers 9.9.9.9\n"

template :: Text
template = "http_port {{PROXY_IP}}:3128\nacl run_net src {{RUN_NET}}\ndns_nameservers {{DNS}}\n"

hostGroups :: HostGroups
hostGroups =
  HostGroups
    ( Map.fromList
        [ ("source", ["github.com"])
        , ("npm", ["registry.npmjs.org", "github.com"])
        , ("rust", ["index.crates.io"])
        ]
    )
