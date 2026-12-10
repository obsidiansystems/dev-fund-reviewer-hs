-- | The issue and its board item, read from an answer to the item query,
-- shaped as GitHub gives it.
module Dfreview.Board.GitHub.AnswersSpec (spec) where

import Data.Aeson (Result (..), Value, fromJSON, object, (.=))
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Board.GitHub.Answers (ItemAnswer (..), ItemNode (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "ItemAnswer" $ do
    it "reads the issue and its board item from under the repository, where the query asks for them" $
      fromJSON (answer [onBoard]) `shouldBe` Success issue
    it "reads an issue that is on no board as one with no items" $
      fromJSON (answer []) `shouldBe` Success issue{answerItemsTotal = 0, answerItems = []}

-- | The @data@ of an answer to the item query for issue 554, shaped as GitHub
-- gives it, with these project items: what the parser is given.
answer :: [Value] -> Value
answer items = object ["repository" .= object ["issue" .= object fields]]
  where
    fields =
      [ "number" .= (554 :: Int)
      , "state" .= ("OPEN" :: Text)
      , "title" .= ("Milestone 1: Ledger client" :: Text)
      , "createdAt" .= ("2026-11-02T00:00:00Z" :: Text)
      , "updatedAt" .= ("2026-11-20T00:00:00Z" :: Text)
      , "url" .= ("https://github.com/canton-foundation/canton-dev-fund/issues/554" :: Text)
      , "author" .= object ["login" .= ("a-grantee" :: Text)]
      , "repository" .= object ["nameWithOwner" .= ("canton-foundation/canton-dev-fund" :: Text)]
      , "labels" .= object ["totalCount" .= (1 :: Int), "nodes" .= [object ["name" .= ("milestone-tracking" :: Text)]]]
      , "projectItems" .= object ["totalCount" .= length items, "nodes" .= items]
      , "timelineItems" .= object ["nodes" .= ([] :: [Value])]
      ]

-- | The issue's item on the Fund's board, in the Status "In Progress".
onBoard :: Value
onBoard =
  object
    [ "id" .= ("PVTI_lADOC1fJdc4Aq3WbzgVb7Ek" :: Text)
    , "isArchived" .= False
    , "project" .= object ["id" .= ("PVT_kwDOC1fJdc4Aq3Wb" :: Text)]
    , "fieldValueByName" .= object ["name" .= ("In Progress" :: Text), "optionId" .= ("47fc9ee4" :: Text)]
    ]

-- | Issue 554 as the writer reads it from that answer.
issue :: ItemAnswer
issue =
  ItemAnswer
    { answerRepository = "canton-foundation/canton-dev-fund"
    , answerState = "OPEN"
    , answerTitle = "Milestone 1: Ledger client"
    , answerNumber = 554
    , answerAuthor = "a-grantee"
    , answerCreatedAt = UTCTime (fromGregorian 2026 11 2) 0
    , answerUpdatedAt = UTCTime (fromGregorian 2026 11 20) 0
    , answerUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/554"
    , answerLabelsTotal = 1
    , answerLabels = ["milestone-tracking"]
    , answerItemsTotal = 1
    , answerItems = [Just ItemNode{itemNodeId = "PVTI_lADOC1fJdc4Aq3WbzgVb7Ek", itemNodeProject = Just "PVT_kwDOC1fJdc4Aq3Wb", itemNodeArchived = False, itemNodeStatus = Just "In Progress"}]
    , answerChanges = []
    }
