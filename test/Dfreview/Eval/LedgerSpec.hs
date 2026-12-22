module Dfreview.Eval.LedgerSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Dfreview.Eval.Ledger
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Ledger" $ do
  it "reads the real ledger and excludes every number its categories name" $ do
    ledger <- readLedger "eval/exclusions.json"
    case ledger of
      Left err -> expectationFailure (show err)
      Right l -> do
        -- computed from eval/exclusions.json: the union of categories'
        -- issues, entries' issue/issues and grants' issues
        Set.size (excluded l) `shouldBe` 321
        Map.member "team" (ledgerCategories l) `shouldBe` True
        Map.member "outOfScope" (ledgerCategories l) `shouldBe` True

  it "counts as the teams' own a milestone of their grants, and one a team member is named on" $ do
    ledger <- readLedger "eval/exclusions.json"
    -- 468 is in a grant of the teams and not in teamAffiliated, 874 the
    -- other way round; 554 was used, but is no team's
    fmap (\l -> map (`Set.member` teamIssues l) [468, 874, 554]) ledger `shouldBe` Right [True, True, False]

  it "takes this grant's own milestones from the entry of pull request 912" $ do
    ledger <- readLedger "eval/exclusions.json"
    -- the issues of Milestones 1 to 3, which the Fund's staff opened on 2026-12-01
    fmap ownGrantIssues ledger `shouldBe` Right (Set.fromList [1141, 1142, 1143])

  it "reads an issue only from the fields that exclude" $ do
    let entry =
          LedgerEntry
            { entryIssue = Just 12
            , entryIssues = Nothing
            , entryDate = Nothing
            , entryBy = Nothing
            , entryWhat = Nothing
            , entryTeam = Nothing
            , entryWhy = Nothing
            , entrySource = Nothing
            , entryMilestone = Nothing
            , entryVia = Just [99]
            }
        ledger =
          Ledger
            { ledgerVersion = 1
            , ledgerUpdated = "2026-10-28"
            , ledgerMethod = Nothing
            , ledgerNote = Nothing
            , ledgerCategories =
                Map.fromList [("development", Category "r" Nothing Nothing (Just [entry]) Nothing Nothing)]
            }
    excluded ledger `shouldBe` Set.fromList [12]
    -- via is a pointer to the twins of 12, not an exclusion of its own
    Set.member 99 (excluded ledger) `shouldBe` False
