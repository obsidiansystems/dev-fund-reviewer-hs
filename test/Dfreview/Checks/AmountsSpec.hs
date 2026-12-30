-- | Tests of how a text writes an amount of Canton Coin, and of the amounts
-- of a delivery report that the proposal nowhere holds.
module Dfreview.Checks.AmountsSpec (spec) where

import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Agent.Canned (facts)
import Dfreview.Checks.Amounts
import Dfreview.Types.Milestone (Context (..), Proposal (..), ReportComment (..), Spec (..))
import Dfreview.Types.TestMilestone (milestone, openProposal)
import Dfreview.Verify.Sources (Facts (..))
import Test.Hspec (describe, it, shouldBe)
import Test.Hspec qualified as H

-- | A proposal that sets the amount of each milestone in a table.
budgeted :: Proposal
budgeted =
  openProposal
    { proposalText =
        T.unlines
          [ "| Milestone | Funding | Paid |"
          , "|---|---|---|"
          , "| M1 - The design | 250,000 CC | On acceptance |"
          , "| M2 - The SDK | 500,000 CC | On acceptance |"
          , "| Total | 750,000CC | |"
          ]
    }

-- | The review of a delivery report of these comments for Milestone 2 of a
-- proposal.
delivering :: Proposal -> [Text] -> Context
delivering proposal bodies = (factsContext facts){contextSpec = milestone{specProposal = Just proposal}, contextDelivery = zipWith comment [1 ..] bodies}

comment :: Int -> Text -> ReportComment
comment ident body =
  ReportComment{reportId = ident, reportAuthor = "alice-dev", reportCreatedAt = UTCTime (fromGregorian 2026 3 9) 0, reportEditedAt = Nothing, reportUrl = "", reportBody = body}

spec :: H.Spec
spec = do
  describe "coinAmounts" $ do
    it "reads an amount in each way that a text writes it, as the same number of coins" $
      concatMap
        (map amountCoins . coinAmounts)
        ["1,600,000 CC", "**1,600,000** CC", "1'600'000 CC", "1600000CC", "1.6M CC", "1600k $CC", "1.6 million Canton Coin", "CC 1,600,000", "Funding (CC): 1,600,000", "| Funding, CC | 1,600,000 |"]
        `shouldBe` replicate 10 1_600_000

    it "gives an amount as the text writes its number, with the unit after it" $
      map amountWords (coinAmounts "CC 1,600,000, then **250k** CC and 1.5 million Canton Coins")
        `shouldBe` ["1,600,000 CC", "250k CC", "1.5 million CC"]

    it "reads no number with another unit or none, none on the lines after the unit, none whose thousands are set off by full stops, and none whose decimals follow a comma" $
      concatMap coinAmounts ["1,600,000 USD", "1,600,000 CCIP messages", "1,600,000 users", "Payments in CC: 1,600,000 transfers", "Paid in CC\n\n12 teams", "1.600.000 CC", "1,6M CC"] `shouldBe` []

  describe "otherAmount" $ do
    it "gives the first line about funding whose amounts the proposal nowhere holds, with its comment and what the proposal sets for the milestone" $ do
      let asked = "The fee was 12 CC.\n**Funding requested:** 650,000 CC (0.65M CC) for Milestone 2, in parts of 325,000 CC\nPayment: 700,000 CC"
      otherAmount (delivering budgeted ["Delivered.", asked])
        `shouldBe` Just
          OtherAmount
            { otherComment = comment 2 asked
            , otherLine = 2
            , otherGiven = [Amount "650,000 CC" 650_000, Amount "325,000 CC" 325_000]
            , otherSet = [(4, Amount "500,000 CC" 500_000)]
            }

    it "takes what the proposal sets from the lines about funding in the milestone's section too, and each amount once" $ do
      let sectioned =
            openProposal
              { proposalText =
                  T.unlines
                    [ "## Milestone 2: The SDK"
                    , "- **Payment:** 500,000 CC, with 50,000 CC for the audit"
                    , "- Volume: 90,000 CC"
                    , "## Budget"
                    , "- Milestone 2: 0.5M CC"
                    , "- Milestone 2, the pilot: 120,000 CC"
                    , "- Payment of the workshops: 80,000 CC"
                    ]
              , proposalSection = Just (1, 3)
              }
      otherSet <$> otherAmount (delivering sectioned ["Funding: 650,000 CC"])
        `shouldBe` Just [(2, Amount "500,000 CC" 500_000), (6, Amount "120,000 CC" 120_000)]

    it "gives nothing for an amount that the proposal holds, in another writing, for the whole grant or for another milestone, alone or beside others" $
      mapMaybe (otherAmount . delivering budgeted . pure) ["Funding: 0.5M CC", "Payment of the grant: 750,000 CC", "Payment: 250,000 CC", "Payment: 500,000 CC, of it 150,000 CC in advance"]
        `shouldBe` []

    it "gives nothing for a line on another milestone, on no payment or on another request, for less than 10,000 CC, and in code, a quote or hidden text" $
      mapMaybe
        (otherAmount . delivering budgeted . pure)
        [ "Payment for Milestone 1: 260,000 CC"
        , "The pool held 650,000 CC."
        , "Pull request 4 sets a limit of 650,000 CC."
        , "The faucet answered 40 transfer requests with 650,000 CC."
        , "Payment: 9,999 CC"
        , "```\npayment 650,000 CC\n```"
        , "> Funding: 650,000 CC"
        , "<!-- Funding: 650,000 CC -->"
        ]
        `shouldBe` []

    it "reads a line on a payout or on a request for the payment, from 10,000 CC on" $ do
      let asked = ["Payout: 10,000 CC", "We request 650,000 CC.", "Grant request: 650,000 CC", "Total request: 650,000 CC", "Amount requested: 650,000 CC", "Requesting 650,000 CC"]
      length (mapMaybe (otherAmount . delivering budgeted . pure) asked) `shouldBe` length asked

    it "gives nothing where the proposal sets no amount for this milestone alone, or one for each month, or the review has no proposal or no milestone's number" $ do
      let asking proposal = delivering proposal ["Funding: 650,000 CC"]
          unset =
            [ "| M1 | 250,000 CC |"
            , "- Payment: 900,000 CC"
            , "- Milestones 1-2: 900,000 CC"
            , "- M2 pays on acceptance (500,000 CC)"
            , "- M2: 5,000 CC"
            , "- M2: 50,000 CC / month"
            , "- M2: 50,000 CC per month"
            , "- M2: 50,000 CC a month"
            , "- M2: 50,000 CC each quarter"
            , "- M2: 50,000 CC every year"
            , "- M2: CC 16,000,000 / year"
            , "| M2 | **50,000 CC** quarterly |"
            ]
      mapMaybe (\text -> otherAmount (asking openProposal{proposalText = text})) unset `shouldBe` []
      mapMaybe (\given -> otherAmount (asking budgeted){contextSpec = given}) [milestone, milestone{specMilestone = Nothing, specProposal = Just budgeted}] `shouldBe` []
