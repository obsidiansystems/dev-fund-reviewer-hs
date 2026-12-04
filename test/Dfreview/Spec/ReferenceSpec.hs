module Dfreview.Spec.ReferenceSpec (spec) where

import Dfreview.Spec.Reference
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Reference" $ do
  it "reads the milestone number from the title forms proposals use" $ do
    milestoneNumber "Milestone 2" `shouldBe` Just "2"
    milestoneNumber "M1" `shouldBe` Just "1"
    milestoneNumber "Milestone 3b" `shouldBe` Just "3b"
    milestoneNumber "Phase 2: Rollout" `shouldBe` Just "2"
    milestoneNumber "Mileston 2" `shouldBe` Just "2"
    milestoneNumber "Some grant #912 - Milestone 1: Report Bot on LocalNet" `shouldBe` Just "1"

  it "names no milestone when the title names several or none" $ do
    milestoneNumber "Milestones 1-3: Core" `shouldBe` Nothing
    milestoneNumber "Milestone 1 and Milestone 2" `shouldBe` Nothing
    milestoneNumber "M1/M2" `shouldBe` Nothing
    milestoneNumber "Milestones and Deliverables" `shouldBe` Nothing
    milestoneNumber "Some grant" `shouldBe` Nothing

  it "reads the PRs an issue names, the title's first" $
    proposalPrs
      "#912 Milestone 1"
      "See https://github.com/canton-dev-fund/pull/913 and canton-dev-fund/issues/914."
      `shouldBe` [912, 913, 914]

  it "reads each PR once and at most three" $ do
    proposalPrs "#912" "canton-dev-fund/pull/912" `shouldBe` [912]
    proposalPrs "#1" "canton-dev-fund/pull/2 canton-dev-fund/pull/3 canton-dev-fund/pull/4"
      `shouldBe` [1, 2, 3]

  it "reads no PR when neither the title nor the body names one" $
    proposalPrs "Milestone 1: Wallet" "It is a wallet." `shouldBe` []
