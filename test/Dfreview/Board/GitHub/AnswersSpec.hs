-- | The board and the issue's item on it, read from answers to the board's
-- two queries, shaped as GitHub gives them.
module Dfreview.Board.GitHub.AnswersSpec (spec) where

import Data.Aeson (Result (..), Value (..), fromJSON)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Board.GitHub.Answers (BoardQuery (..), FieldNode (..), ItemAnswer (..), ItemNode (..), OptionNode (..), OrgNode (..), ProjectNode (..), StatusChangeNode (..))
import Dfreview.Board.TestAnswers (boardData, fundBoardId, issueData, onBoard, otherField, person, statusChange, statusField)
import Test.Hspec

spec :: Spec
spec = do
  describe "BoardQuery" $ do
    it "reads the project, its Status field and the field's options from under the organization" $
      fromJSON (boardData (statusField ["In Progress", "Ready for Milestone Review"])) `shouldBe` Success (fundBoard status)
    it "reads a field of another type, of which GitHub sends only the type" $
      fromJSON (boardData otherField)
        `shouldBe` Success (fundBoard FieldNode{fieldNodeType = "ProjectV2Field", fieldNodeId = "", fieldNodeName = "", fieldNodeOptions = []})
  describe "ItemAnswer" $ do
    it "reads the issue and its board item from under the repository, where the query asks for them" $
      fromJSON (issueData 554 [onBoard "In Progress"] []) `shouldBe` Success issue
    it "reads an issue that is on no board as one with no items" $
      fromJSON (issueData 554 [] []) `shouldBe` Success issue{answerItemsTotal = 0, answerItems = []}
    it "keeps an item that GitHub answered as null, beside the item on the board" $
      fromJSON (issueData 554 [Null, onBoard "In Progress"] []) `shouldBe` Success issue{answerItemsTotal = 2, answerItems = Nothing : answerItems issue}
    it "reads who changed the Status, when, on which board, and to what" $
      fromJSON (issueData 554 [onBoard "In Progress"] [statusChange fundBoardId "2026-11-19T09:30:00Z" person]) `shouldBe` Success issue{answerChanges = [change]}

-- | The Fund's board as the writer reads it, with this field.
fundBoard :: FieldNode -> BoardQuery
fundBoard field = BoardQuery (Just (OrgNode (Just project)))
  where
    project =
      ProjectNode
        { projectNodeId = "PVT_kwDOC1fJdc4Aq3Wb"
        , projectNodeTitle = "Dev Fund Milestones"
        , projectNodeClosed = False
        , projectNodeField = Just field
        }

-- | The Status field as the writer reads it, with two of its options.
status :: FieldNode
status =
  FieldNode
    { fieldNodeType = "ProjectV2SingleSelectField"
    , fieldNodeId = "PVTSSF_lADOC1fJdc4Aq3WbzgjZ2kM"
    , fieldNodeName = "Status"
    , fieldNodeOptions =
        [ OptionNode{optionNodeId = "id of In Progress", optionNodeName = "In Progress"}
        , OptionNode{optionNodeId = "id of Ready for Milestone Review", optionNodeName = "Ready for Milestone Review"}
        ]
    }

-- | Issue 554 as the writer reads it, with its item on the board and no
-- Status change.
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

-- | A person's change of the item's Status on the Fund's board, as the
-- writer reads it.
change :: StatusChangeNode
change =
  StatusChangeNode
    { statusAt = Just (UTCTime (fromGregorian 2026 11 19) 34200)
    , statusAutomated = False
    , statusActorType = Just "User"
    , statusActorLogin = Just "a-reviewer"
    , statusProject = Just "PVT_kwDOC1fJdc4Aq3Wb"
    , statusTo = "In Progress"
    }
