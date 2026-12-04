module Dfreview.Eval.LedgerSpec (spec) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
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
        Set.size (excluded l) `shouldBe` 318
        Map.member "team" (ledgerCategories l) `shouldBe` True
        Map.member "outOfScope" (ledgerCategories l) `shouldBe` True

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
