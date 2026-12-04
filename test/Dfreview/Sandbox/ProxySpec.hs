-- | The session's network address and the proxy's allow list and rendered
-- configuration.
module Dfreview.Sandbox.ProxySpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Sandbox.Proxy (HostGroups (..), approvedHosts, squidConf)
import Dfreview.Sandbox.Session (subnetOf)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Proxy" $ do
  it "gives each session number a subnet of its own" $ do
    subnetOf 4 `shouldBe` "10.231.4.0/24"
    subnetOf 200 `shouldBe` "10.231.200.0/24"
    subnetOf 4 `shouldNotBe` subnetOf 5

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
