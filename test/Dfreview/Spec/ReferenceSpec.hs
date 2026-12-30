module Dfreview.Spec.ReferenceSpec (spec) where

import Data.Text (Text)
import Dfreview.Spec.Reference
import Dfreview.Spec.Title
import Test.Hspec

numberOf :: Text -> Maybe Text
numberOf = refNumber . milestoneOf

spec :: Spec
spec = describe "Dfreview.Spec.Reference" $ do
  it "reads the milestone number from the title forms proposals use" $ do
    numberOf "Milestone 2" `shouldBe` Just "2"
    numberOf "M1" `shouldBe` Just "1"
    numberOf "Milestone 3b" `shouldBe` Just "3b"
    numberOf "Phase 2: Rollout" `shouldBe` Just "2"
    numberOf "Mileston 2" `shouldBe` Just "2"
    numberOf "Some grant #912 - Milestone 1: Report Bot on LocalNet" `shouldBe` Just "1"

  it "reads the milestone's name after its number" $ do
    refTitle (milestoneOf "Some grant #912 - Milestone 1: Report Bot on LocalNet") `shouldBe` Just "Report Bot on LocalNet"
    refTitle (milestoneOf "Milestone 2 (Performance Based): SDK") `shouldBe` Just "SDK"
    refTitle (milestoneOf "Milestone 2") `shouldBe` Nothing

  it "reads the words after the PR's number first, since a grant's own name can hold a phase" $
    numberOf "Wallet Phase 2 #912 - Milestone 1: Core" `shouldBe` Just "1"

  it "names no single milestone when the title names several" $ do
    refSeveral (milestoneOf "Milestones 1-3: Core") `shouldBe` ["1", "2", "3"]
    refSeveral (milestoneOf "Milestone 1 and Milestone 2") `shouldBe` ["1", "2"]
    refSeveral (milestoneOf "M1/M2") `shouldBe` ["1", "2"]
    numberOf "Milestones 1-3: Core" `shouldBe` Nothing

  it "writes several milestones as a range when three or more follow each other, else one by one" $ do
    severalNamed ["1", "2", "3"] `shouldBe` "Milestones 1 to 3"
    severalNamed ["1", "2"] `shouldBe` "Milestones 1 and 2"
    severalNamed ["1", "3", "5"] `shouldBe` "Milestones 1, 3 and 5"

  it "gives the number of each milestone that a title names, or none" $ do
    milestoneNumbers "Some grant #912 - Milestone 3B: Core" `shouldBe` ["3b"]
    milestoneNumbers "Milestones 1-3: Core" `shouldBe` ["1", "2", "3"]
    milestoneNumbers "Some grant" `shouldBe` []

  it "takes a hyphen between blanks for a range only after a plural or before another milestone" $ do
    numberOf "Milestone 2 - 4 weeks of work" `shouldBe` Just "2"
    refSeveral (milestoneOf "Milestones 2 - 4") `shouldBe` ["2", "3", "4"]

  it "takes no amount and no year after a comma for a milestone" $
    numberOf "Milestone 4, 100,000 CC" `shouldBe` Just "4"

  it "says so when the title has the word and no number it can read" $ do
    refUnread (milestoneOf "Milestones and Deliverables") `shouldBe` True
    refUnread (milestoneOf "Some grant") `shouldBe` False
    numberOf "Some grant" `shouldBe` Nothing

  it "holds two writings of one number equal, and sorts numbers as a reader would" $ do
    numKey "01.2" `shouldBe` numKey "1.2"
    numKey "3B" `shouldBe` numKey "3b"
    compareNumbers "2" "10" `shouldBe` LT
    compareNumbers "1.2" "1.10" `shouldBe` LT
    compareNumbers "3a" "3b" `shouldBe` LT

  it "reads the PRs an issue names, the title's first" $
    proposalPrs
      "#912 Milestone 1"
      "See https://github.com/canton-dev-fund/pull/913 and canton-dev-fund/issues/914."
      `shouldBe` [912, 913, 914]

  it "reads each PR once and at most three" $ do
    proposalPrs "#912" "canton-dev-fund/pull/912" `shouldBe` [912]
    proposalPrs "#1" "canton-dev-fund/pull/2 canton-dev-fund/pull/3 canton-dev-fund/pull/4"
      `shouldBe` [1, 2, 3]

  it "takes a number right before the title's word milestone for the PR only when neither a # nor a link names one" $ do
    proposalPrs "Wallet Kit V2 97 - Milestone 2" "It is a wallet." `shouldBe` [97]
    proposalPrs "Wallet Kit 159 Milestone 1: Wallet" "It is a wallet." `shouldBe` [159]
    proposalPrs "Wallet Kit 159 Milestone 1" "See canton-dev-fund/pull/160." `shouldBe` [160]
    proposalPrs "#184 Wallet Kit 2026 Milestone 1" "It is a wallet." `shouldBe` [184]
    proposalPrs "Wallet Kit V22 Milestone 1" "It is a wallet." `shouldBe` []
    proposalPrs "Wallet Kit, Phase 2 Milestone 1" "It is a wallet." `shouldBe` []
    map (`proposalPrs` "It is a wallet.") ["Wallet Kit 97: Milestone 2", "Wallet Kit 97 – Milestone 2", "Wallet Kit 1097 — Milestone 2"] `shouldBe` [[97], [97], [1097]]
    map (`proposalPrs` "It is a wallet.") ["CIP-104 Milestone 1", "Wallet Kit 2.10 Milestone 1", "Wallet Kit 20261 Milestone 1"] `shouldBe` [[], [], []]

  it "reads no PR when neither the title nor the body names one" $
    proposalPrs "Milestone 1: Wallet" "It is a wallet." `shouldBe` []
