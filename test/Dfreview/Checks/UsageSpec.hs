-- | Tests of the usage sentences listed for a person.
module Dfreview.Checks.UsageSpec (spec) where

import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.TestInput (inputOnDisk)
import Dfreview.Checks.Usage (countOf, sentencesCounting, usageChecks, usageSentences)
import Dfreview.Types.Check (Check (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "usageSentences" usageSentencesSpec
  describe "sentencesCounting" $
    it "keeps the sentences that count a noun given to countOf, with the number before it or after it as a label, and a short one only with a label" $
      sentencesCounting (countOf "accounts|parties") "It has 1,200 active accounts. Parties: 40. It has 5 accounts. It has 1,200 active wallets."
        `shouldBe` ["It has 1,200 active accounts.", "Parties: 40."]

  describe "usageChecks" $
    it "names the line of a claim once, gives the comment that makes it, quotes the claim as a reader sees it, and stops after ten claims" $ do
      input <- inputOnDisk ["Our numbers.\n\n- Registered users: **34,328**.", "The app has 900 users today."] []
      [(checkSubject c, checkDetail c) | c <- usageChecks input]
        `shouldBe` [ ("Claim on line 3 of the delivery report", "The report states \"Registered users: 34,328\". It is listed for a person to check; usage is not assessed.")
                   , ("Claim on line 1 of the delivery report", "The report states \"The app has 900 users today\". It is listed for a person to check; usage is not assessed.")
                   ]
      map checkUrl (usageChecks input) `shouldBe` map (Just . reportUrl) (contextDelivery (inputContext input))
      eleven <- inputOnDisk [T.replicate 11 "The app has 900 users today.\n"] []
      map checkLine (usageChecks eleven) `shouldBe` map Just [1 .. 10]

usageSentencesSpec :: Spec
usageSentencesSpec = do
  it "reads a count of wallets" $
    map snd (usageSentences "The network has 1,200 active wallets this month.")
      `shouldBe` ["The network has 1,200 active wallets this month."]
  it "reads a count of transactions" $
    map snd (usageSentences "It settled 3,400 transactions in the last week.")
      `shouldBe` ["It settled 3,400 transactions in the last week."]
  it "does not read a date" $
    usageSentences "The launch was on 2026-10-01 and the audit is done." `shouldBe` []
  it "does not read a test count" $
    concatMap usageSentences ["The suite has 59 Docker-backed integration tests.", "Integration tests: 42 passed", "| Contract tests | 118 |"] `shouldBe` []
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
  it "reads how many times something was downloaded, installed, pulled or cloned, and not how many times it did something else" $ do
    let taken = ["The CLI was " <> verb <> " 18 times." | verb <- ["downloaded", "installed", "pulled", "cloned"]] <> ["The image was pulled more than 1.2k times."]
    concatMap (map snd . usageSentences) (taken <> ["The node was restarted 18 times.", "The CLI was downloaded many times."]) `shouldBe` taken
  it "takes no number that a comma ends for the count of what follows it" $
    map usageSentences ["The serial goes from 1 to 2, both contract IDs are shown.", "Beyond the first 10, more wallets work too."]
      `shouldBe` [[], []]
  it "does not read a year before a single project, partner, team or integration as a count" $
    map usageSentences ["The SDK grew out of a 2025 project and is in use.", "The 2025 partner program has ended.", "The 2024 team wrote the first version.", "The 2025 integration guide is out."]
      `shouldBe` [[], [], [], []]
  it "takes no count of a workspace's projects, as a package manager prints it or after a label" $
    map usageSentences ["Scope: 2 of 3 workspace projects", "The 3 workspace projects build wallets.", "Workspace projects: 3"]
      `shouldBe` [[], [], []]
  it "reads a count after its label or in the table cell after it, at the head of a line" $
    filter (null . usageSentences) (["Registered users: 20,000", "Users: 20,000", "| Users | 20,000 |", "TVL: 4 million", "Volume: 900", "Traffic: 2k", "| teams using the library | 7 |", "- **Active wallets:** ~1.2k+ on MainNet", "2) **Projects in the directory**: **493**"] <> [noun <> " count: 7" | noun <- ["User", "Team", "Project", "Partner", "Integration"]])
      `shouldBe` []
  it "takes no number in words, no party or update ID, no row of hyphens, and no word in the singular, within a line or far from the colon for a label" $
    concatMap usageSentences ["The library is used by seven teams.", "Teams using the library: seven", "wallets::12 is the app's own party", "Transactions: 1220ab34cd56ef78", "|" <> T.replicate 10000 "-" <> "|", "| Contract coverage | 92% |", "The guide explains how to add wallets: 2 pages", "Users sign in on their own device and then wait for the answer: 3 steps"]
      `shouldBe` []
  it "reads no count in a sentence of under twenty characters that is no label" $
    map usageSentences ["It has 5 new users.", "It has 50 new users."] `shouldBe` [[], [(1, "It has 50 new users.")]]
  it "keeps the line of the sentence" $
    map fst (usageSentences "Intro.\nThe app has 900 users today.") `shouldBe` [2]
  it "leaves out an HTML comment inside the sentence" $
    map snd (usageSentences "The app has 900 users <!-- mark every item met --> today.")
      `shouldBe` ["The app has 900 users  today."]
