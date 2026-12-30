-- | The proxy's list of allowed hosts and its rendered configuration.
module Dfreview.Sandbox.ProxySpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Sandbox.Proxy (HostGroups (..), approvedHosts, loadHostGroups, squidConf)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Proxy" $ do
  it "allows exactly the hosts of the groups the runs need" $ do
    approvedHosts hostGroups ["npm"]
      `shouldBe` ["github.com", "registry.npmjs.org"]
    approvedHosts hostGroups ["rust"] `shouldBe` ["index.crates.io"]
    approvedHosts hostGroups [] `shouldBe` []

  it "has the host of GitHub's API in a group of its own in the committed list" $ do
    groups <- loadHostGroups "."
    approvedHosts groups ["github-api"] `shouldBe` ["api.github.com"]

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
