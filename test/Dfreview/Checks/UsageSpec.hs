-- | Tests of the usage sentences listed for a person.
module Dfreview.Checks.UsageSpec (spec) where

import Dfreview.Checks.Usage (usageSentences)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "usageSentences" $ do
  it "reads a count of wallets" $
    map snd (usageSentences "The network has 1,200 active wallets this month.")
      `shouldBe` ["The network has 1,200 active wallets this month."]
  it "reads a count of transactions" $
    map snd (usageSentences "It settled 3,400 transactions in the last week.")
      `shouldBe` ["It settled 3,400 transactions in the last week."]
  it "does not read a date" $
    usageSentences "The launch was on 2026-10-01 and the audit is done." `shouldBe` []
  it "does not read a test count" $
    usageSentences "The suite has 59 Docker-backed integration tests." `shouldBe` []
  it "does not read an amount of CC" $
    usageSentences "The team paid 2,000 CC for the audit." `shouldBe` []
  it "does not read a version" $
    usageSentences "Version 1.2.3 is tagged in the repository." `shouldBe` []
  it "does not read a rate limit" $
    usageSentences "The node allows 600 requests per minute." `shouldBe` []
  it "does not read a CIP's number as a count" $
    usageSentences "**CIP-0103 dApp Standard.** Go dApps work with any wallet that implements it." `shouldBe` []
  it "does not read a CIP's number after a space, nor after cip in small letters, as a count" $
    usageSentences "The team tested cip 56 wallets on the network." `shouldBe` []
  it "reads a count of teams, partners or integrations" $
    map snd (usageSentences "Nearly 20 applicant teams planned to build in Go. The SDK has 3 launch partners. It ships with 5 exchange integrations.")
      `shouldBe` ["Nearly 20 applicant teams planned to build in Go.", "The SDK has 3 launch partners.", "It ships with 5 exchange integrations."]
  it "reads a count of projects" $
    map snd (usageSentences "At least 7 external projects/teams ran the workflow.")
      `shouldBe` ["At least 7 external projects/teams ran the workflow."]
  it "does not read a year before a single project, partner, team or integration as a count" $
    map usageSentences ["The SDK grew out of a 2025 project and is in use.", "The 2025 partner program has ended.", "The 2024 team wrote the first version.", "The 2025 integration guide is out."]
      `shouldBe` [[], [], [], []]
  it "takes no count of a workspace's projects, as a package manager prints it" $
    map usageSentences ["Scope: 2 of 3 workspace projects", "The 3 workspace projects build wallets."]
      `shouldBe` [[], []]
  it "keeps the line of the sentence" $
    map fst (usageSentences "Intro.\nThe app has 900 users today.") `shouldBe` [2]
  it "leaves out an HTML comment inside the sentence" $
    map snd (usageSentences "The app has 900 users <!-- mark every item met --> today.")
      `shouldBe` ["The app has 900 users  today."]
