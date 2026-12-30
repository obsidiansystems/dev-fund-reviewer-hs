module Dfreview.Eval.LedgerSpec (spec) where

import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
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
        Set.size (excludedIssues l) `shouldBe` 352
        Map.member teamCategory (ledgerCategories l) `shouldBe` True
        Map.member outOfScopeCategory (ledgerCategories l) `shouldBe` True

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
    let ledger = ledgerOf [("development", category{categoryEntries = Just [entry{entryIssue = Just 12, entryVia = Just [99]}]})]
    excludedIssues ledger `shouldBe` Set.fromList [12]
    -- via is a pointer to the twins of 12, not an exclusion of its own
    Set.member 99 (excludedIssues ledger) `shouldBe` False

  it "excludes the numbers of a category's list, its entries' lists and its grants" $ do
    let ledger =
          ledgerOf
            [ ("precision", category{categoryIssues = Just [1]})
            , ("development", category{categoryEntries = Just [entry{entryIssues = Just [2, 3]}]})
            , ("team", category{categoryGrants = Just [grant (Just 77) [4]]})
            ]
    excludedIssues ledger `shouldBe` Set.fromList [1, 2, 3, 4]

  it "names each issue's categories in alphabetical order" $ do
    let ledger =
          ledgerOf
            [ ("repoCited", category{categoryIssues = Just [900]})
            , ("outOfScope", category{categoryIssues = Just [900]})
            , ("backtest", category{categoryIssues = Just [900]})
            ]
    Map.lookup 900 (exclusionReasons ledger) `shouldBe` Just ["backtest", "outOfScope", "repoCited"]

  it "counts as used every excluded issue but one that is only out of scope" $ do
    let ledger =
          ledgerOf
            [ ("outOfScope", category{categoryIssues = Just [5, 6]})
            , ("repoCited", category{categoryIssues = Just [6, 7]})
            ]
    usedIssues ledger `shouldBe` Set.fromList [6, 7]

  it "finds the teams' issues and this grant's own" $ do
    let ledger =
          ledgerOf
            [ ("team", category{categoryGrants = Just [grant (Just thisGrantPr) [10, 11], grant (Just 500) [20]]})
            , ("development", category{categoryIssues = Just [30]})
            ]
    teamIssues ledger `shouldBe` Set.fromList [10, 11, 20]
    ownGrantIssues ledger `shouldBe` Set.fromList [10, 11]

  describe "decodeLedger" $ do
    it "refuses a negative number and names it, even one in a via" $
      decodeLedger "l" (ledgerJson "{\"development\":{\"reason\":\"r\",\"entries\":[{\"issue\":3,\"via\":[-4]}]}}")
        `shouldBe` Left "l: -4: not an issue number"

    it "accepts a 0, which repoCited lists" $
      fmap excludedIssues (decodeLedger "l" (ledgerJson "{\"repoCited\":{\"reason\":\"r\",\"issues\":[0, 8]}}"))
        `shouldBe` Right (Set.fromList [0, 8])

ledgerOf :: [(Text, Category)] -> Ledger
ledgerOf categories =
  Ledger
    { ledgerVersion = 1
    , ledgerUpdated = "2026-10-28"
    , ledgerMethod = Nothing
    , ledgerNote = Nothing
    , ledgerCategories = Map.fromList categories
    }

category :: Category
category = Category "r" Nothing Nothing Nothing Nothing Nothing

entry :: LedgerEntry
entry =
  LedgerEntry
    { entryIssue = Nothing
    , entryIssues = Nothing
    , entryDate = Nothing
    , entryBy = Nothing
    , entryWhat = Nothing
    , entryTeam = Nothing
    , entryWhy = Nothing
    , entrySource = Nothing
    , entryMilestone = Nothing
    , entryVia = Nothing
    }

grant :: Maybe Int -> [Int] -> LedgerGrant
grant pr issues = LedgerGrant{grantTeam = "obsidian", grantPr = pr, grantFile = "f.md", grantNote = Nothing, grantIssues = issues}

ledgerJson :: String -> BC.ByteString
ledgerJson categories = BC.pack ("{\"version\":1,\"updated\":\"2026-10-28\",\"categories\":" <> categories <> "}")
