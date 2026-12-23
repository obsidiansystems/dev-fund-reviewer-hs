-- | The firewall rules of the egress bridge, and the reading of a host's
-- INPUT chain.
module Dfreview.Host.Admin.IptablesSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Host.Admin.Iptables
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Host.Admin.Iptables" $ do
  describe "splitWords" $ do
    it "keeps a quoted comment as one argument" $
      splitWords "-A DOCKER-USER -i dfr-sbx-e -m comment --comment \"two words\" -j DROP"
        `shouldBe` ["-A", "DOCKER-USER", "-i", "dfr-sbx-e", "-m", "comment", "--comment", "two words", "-j", "DROP"]

    it "reads an escaped quote inside a quoted argument" $
      splitWords "--comment \"say \\\"hi\\\"\" -j DROP" `shouldBe` ["--comment", "say \"hi\"", "-j", "DROP"]

  describe "chainRules" $ do
    it "lists the rules of the named chain only, without the chain's name" $
      chainRules "DOCKER-USER" "-N DOCKER-USER\n-A DOCKER-USER -i dfr-sbx-e -j DROP\n-A INPUT -j ACCEPT\n"
        `shouldBe` [["-i", "dfr-sbx-e", "-j", "DROP"]]

    it "finds our rules but not a rule that only mentions the bridge in a comment" $ do
      let listing = "-A DOCKER-USER -i eth0 -m comment --comment \"-i dfr-sbx-e\" -j ACCEPT\n-A DOCKER-USER -i dfr-sbx-e -j DROP\n"
      filter matchesBridge (chainRules "DOCKER-USER" listing) `shouldBe` [["-i", "dfr-sbx-e", "-j", "DROP"]]

  describe "egressRules" $ do
    let rules = egressRules ["1.1.1.1", "9.9.9.9"]

    it "matches the egress bridge in every rule" $
      rules `shouldSatisfy` all matchesBridge

    it "ends by dropping everything that no earlier rule let through" $
      last rules `shouldBe` ["-i", "dfr-sbx-e", "-j", "DROP"]

    it "drops private ranges before it lets port 443 through" $ do
      let position rule = length (takeWhile (/= rule) rules)
      position ["-d", "10.0.0.0/8", "-i", "dfr-sbx-e", "-j", "DROP"]
        `shouldSatisfy` (< position ["-i", "dfr-sbx-e", "-p", "tcp", "-m", "tcp", "--dport", "443", "-j", "RETURN"])

    it "lets DNS through to the configured resolvers only" $ do
      let dns = [rule | rule <- rules, "53" `elem` rule]
      length dns `shouldBe` 4
      dns `shouldSatisfy` all (\rule -> any (`elem` rule) ["1.1.1.1/32", "9.9.9.9/32"])

    it "produces rules that iptables prints back the same way" $ do
      -- `up` finds its own rules again by reading `iptables -S`
      chainRules "DOCKER-USER" (T.unlines [T.unwords ("-A" : "DOCKER-USER" : rule) | rule <- rules]) `shouldBe` rules
      [rule | rule <- rules, "-d" `elem` rule] `shouldSatisfy` all ((== ["-d"]) . take 1)

  describe "rulesInPlace" $ do
    let wanted = egressRules ["1.1.1.1"]

    it "accepts the wanted rules at the start of the chain" $
      rulesInPlace wanted (wanted <> [["-j", "RETURN"]]) `shouldBe` True

    it "rejects them behind another rule, or with a stray rule of ours after them" $ do
      rulesInPlace wanted (["-j", "ACCEPT"] : wanted) `shouldBe` False
      rulesInPlace wanted (wanted <> [["-i", "dfr-sbx-e", "-j", "ACCEPT"]]) `shouldBe` False

  describe "inputDrop" $ do
    it "says absent when INPUT has no drop rule for the bridge" $
      inputDrop (table ["-A INPUT -i lo -j ACCEPT"]) `shouldBe` DropAbsent

    it "says first when the rule is the first of INPUT" $
      inputDrop (table [dropRule, "-A INPUT -j ACCEPT"]) `shouldBe` DropFirst

    it "counts an accepting rule before the drop rule" $
      inputDrop (table ["-A INPUT -p tcp -m tcp --dport 22 -j ACCEPT", dropRule]) `shouldBe` DropAfter 1

    it "ignores an earlier rule that is bound to another interface" $
      inputDrop (table ["-A INPUT -i lo -j ACCEPT", "-A INPUT -i eth0 -j ACCEPT", dropRule]) `shouldBe` DropFirst

    it "counts an earlier rule bound to a wildcard or a negated interface" $
      inputDrop (table ["-A INPUT -i dfr+ -j ACCEPT", "-A INPUT ! -i eth0 -j ACCEPT", dropRule]) `shouldBe` DropAfter 2

    it "follows a jump into a chain that accepts, through chains in between" $
      inputDrop (table ["-A INPUT -j ufw-before", dropRule, "-A ufw-before -j ufw-user", "-A ufw-user -p tcp -j ACCEPT"])
        `shouldBe` DropAfter 1

    it "does not count a jump into a chain that never accepts" $
      inputDrop (table ["-A INPUT -j LOGGING", dropRule, "-A LOGGING -j LOG", "-A LOGGING -j DROP"]) `shouldBe` DropFirst

    it "counts an earlier RETURN unless the policy of INPUT is DROP" $ do
      inputDrop (table ["-A INPUT -p icmp -j RETURN", dropRule]) `shouldBe` DropAfter 1
      inputDrop (T.unlines ["-P INPUT DROP", "-A INPUT -p icmp -j RETURN", dropRule]) `shouldBe` DropFirst

    it "is not fooled by a comment that names another interface" $
      inputDrop (table ["-A INPUT -m comment --comment \"-i eth0\" -j ACCEPT", dropRule]) `shouldBe` DropAfter 1

table :: [Text] -> Text
table rules = T.unlines ("-P INPUT ACCEPT" : rules)

dropRule :: Text
dropRule = "-A INPUT -i dfr-sbx-e -j DROP"
