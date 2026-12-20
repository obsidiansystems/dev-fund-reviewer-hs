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
  it "keeps the line of the sentence" $
    map fst (usageSentences "Intro.\nThe app has 900 users today.") `shouldBe` [2]
  it "leaves out an HTML comment inside the sentence" $
    map snd (usageSentences "The app has 900 users <!-- mark every item met --> today.")
      `shouldBe` ["The app has 900 users  today."]
