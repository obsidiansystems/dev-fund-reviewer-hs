-- | What the host check concludes from what the host's commands print,
-- and the reading of the host's settings files.
module Dfreview.Host.Admin.CheckSpec (spec) where

import Data.Text qualified as T
import Dfreview.Host.Admin.Check.Rows
import Dfreview.Host.Admin.Check.Service (keyText)
import Dfreview.Host.Admin.EnvFile (setting, withSetting)
import Dfreview.Host.Admin.Iptables (InputDrop (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Host.Admin.Check" $ do
  describe "versionAtLeast" $ do
    it "compares the leading numbers of a kernel release" $ do
      versionAtLeast [5, 6] "6.17.0-42-generic" `shouldBe` True
      versionAtLeast [5, 6] "5.4.0-200-generic" `shouldBe` False
      versionAtLeast [5, 6] "5.10" `shouldBe` True

    it "compares numbers, not text" $
      versionAtLeast [26, 0, 0] "9.1.2" `shouldBe` False

    it "rejects text with no version in it" $
      versionAtLeast [26, 0, 0] "none" `shouldBe` False

  it "recognizes a Docker that is installed as a snap" $ do
    rowVerdict (snapRow ["/snap/bin/docker", "/usr/bin/snap"]) `shouldBe` Bad
    rowVerdict (snapRow ["/usr/bin/docker"]) `shouldBe` Good
    rowVerdict (snapRow []) `shouldBe` Good

  it "is ready only when no line reports something missing" $ do
    ready [need "a" "" True, note "b" "anything"] `shouldBe` True
    ready [need "a" "" True, need "b" "" False] `shouldBe` False

  describe "routesRow" $ do
    let row = routesRow "10.231.0.0/16 free" "10.231." "dfr-sbx-"

    it "accepts routes of the range through our own bridges" $
      rowVerdict (row "default via 192.168.1.1 dev eth0\n10.231.4.0/24 dev dfr-sbx-4 proto kernel scope link\n") `shouldBe` Good

    it "rejects a route of the range through someone else's device" $
      rowVerdict (row "10.231.9.0/24 dev br-1234 proto kernel scope link\n") `shouldBe` Bad

  describe "publishedPortsRow" $ do
    it "accepts ports that an image only exposes" $
      rowVerdict (publishedPortsRow (Just "dfr-ln-s1-canton-1 5001/tcp\nother 0.0.0.0:80->80/tcp\n")) `shouldBe` Good

    it "rejects a container of ours that publishes a port" $
      rowVerdict (publishedPortsRow (Just "dfr-ln-s1-nginx-1 0.0.0.0:3000->3000/tcp\n")) `shouldBe` Bad

    it "rejects a list that could not be read" $
      rowVerdict (publishedPortsRow Nothing) `shouldBe` Bad

  describe "inputDropRow" $ do
    it "needs the rule first on a host that chose it" $ do
      rowVerdict (inputDropRow (Just True) DropFirst) `shouldBe` Good
      rowVerdict (inputDropRow (Just True) (DropAfter 2)) `shouldBe` Bad
      rowVerdict (inputDropRow (Just True) DropAbsent) `shouldBe` Bad

    it "only informs on a host that chose to leave INPUT alone" $
      rowVerdict (inputDropRow (Just False) DropAbsent) `shouldBe` Note

    it "is not ready on a host that has not chosen" $
      rowVerdict (inputDropRow Nothing DropFirst) `shouldBe` Bad

  describe "keyText" $ do
    it "accepts a key the installation lists" $
      snd (keyText "/etc/dfreview/host-key" ["0123456789abcdef"] (Right "0123456789abcdef")) `shouldBe` True

    it "rejects a key the installation does not list" $
      snd (keyText "/etc/dfreview/host-key" [] (Right "0123456789abcdef")) `shouldBe` False

  describe "settings files" $ do
    let text = T.unlines ["# a comment", "DFREVIEW_HOST_PORT=8743", "  NAME = \"quoted value\" ", "DFREVIEW_HOST_PORT=9000"]

    it "reads the last line that sets a name" $
      setting "DFREVIEW_HOST_PORT" text `shouldBe` Just "9000"

    it "strips white space and quotes" $
      setting "NAME" text `shouldBe` Just "quoted value"

    it "finds nothing for a name that is only mentioned in a comment" $
      setting "a" text `shouldBe` Nothing

    it "replaces every earlier line when a name is set" $ do
      let updated = withSetting "DFREVIEW_HOST_PORT" "1" text
      setting "DFREVIEW_HOST_PORT" updated `shouldBe` Just "1"
      length (filter (T.isPrefixOf "DFREVIEW_HOST_PORT") (T.lines updated)) `shouldBe` 1
