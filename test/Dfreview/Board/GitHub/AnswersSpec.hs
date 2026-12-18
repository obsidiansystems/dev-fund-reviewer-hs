-- | The board and the issue's item on it, read from answers to the board's
-- two queries, shaped as GitHub gives them.
module Dfreview.Board.GitHub.AnswersSpec (spec) where

import Data.Aeson (Result (..), Value (..), fromJSON, object, (.=))
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Board.GitHub.Answers (BoardQuery (..), FieldNode (..), ItemAnswer (..), ItemNode (..), OptionNode (..), OrgNode (..), ProjectNode (..), StatusChangeNode (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "BoardQuery" $ do
    it "reads the project, its Status field and the field's options from under the organization" $
      fromJSON (board statusField) `shouldBe` Success (fundBoard status)
    it "reads a field of another type, of which GitHub sends only the type" $
      fromJSON (board (object ["__typename" .= ("ProjectV2Field" :: Text)]))
        `shouldBe` Success (fundBoard FieldNode{fieldNodeType = "ProjectV2Field", fieldNodeId = "", fieldNodeName = "", fieldNodeOptions = []})
  describe "ItemAnswer" $ do
    it "reads the issue and its board item from under the repository, where the query asks for them" $
      fromJSON (answer [onBoard] []) `shouldBe` Success issue
    it "reads an issue that is on no board as one with no items" $
      fromJSON (answer [] []) `shouldBe` Success issue{answerItemsTotal = 0, answerItems = []}
    it "keeps an item that GitHub answered as null, beside the item on the board" $
      fromJSON (answer [Null, onBoard] []) `shouldBe` Success issue{answerItemsTotal = 2, answerItems = Nothing : answerItems issue}
    it "reads who changed the Status, when, and on which board" $
      fromJSON (answer [onBoard] [statusChange]) `shouldBe` Success issue{answerChanges = [change]}

-- | The @data@ of an answer to the board query for the Fund's board, shaped
-- as GitHub gives it, with this field: what the parser is given.
board :: Value -> Value
board field = object ["organization" .= object ["projectV2" .= object fields]]
  where
    fields =
      [ "id" .= ("PVT_kwDOC1fJdc4Aq3Wb" :: Text)
      , "title" .= ("Dev Fund Milestones" :: Text)
      , "closed" .= False
      , "field" .= field
      ]

-- | The board's Status field, with two of its options.
statusField :: Value
statusField =
  object
    [ "__typename" .= ("ProjectV2SingleSelectField" :: Text)
    , "id" .= ("PVTSSF_lADOC1fJdc4Aq3WbzgjZ2kM" :: Text)
    , "name" .= ("Status" :: Text)
    , "options" .= [option "47fc9ee4" "In Progress", option "98236657" "Ready for Milestone Review"]
    ]
  where
    option :: Text -> Text -> Value
    option ident name = object ["id" .= ident, "name" .= name]

-- | The board as the writer reads it from that answer, with this field.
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

-- | The Status field as the writer reads it.
status :: FieldNode
status =
  FieldNode
    { fieldNodeType = "ProjectV2SingleSelectField"
    , fieldNodeId = "PVTSSF_lADOC1fJdc4Aq3WbzgjZ2kM"
    , fieldNodeName = "Status"
    , fieldNodeOptions =
        [ OptionNode{optionNodeId = "47fc9ee4", optionNodeName = "In Progress"}
        , OptionNode{optionNodeId = "98236657", optionNodeName = "Ready for Milestone Review"}
        ]
    }

-- | The @data@ of an answer to the item query for issue 554, shaped as GitHub
-- gives it, with these project items and Status changes: what the parser is
-- given.
answer :: [Value] -> [Value] -> Value
answer items changes = object ["repository" .= object ["issue" .= object fields]]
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
      , "timelineItems" .= object ["nodes" .= changes]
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

-- | A person's change of the item's Status on the Fund's board.
statusChange :: Value
statusChange =
  object
    [ "createdAt" .= ("2026-11-19T09:30:00Z" :: Text)
    , "wasAutomated" .= False
    , "actor" .= object ["__typename" .= ("User" :: Text), "login" .= ("a-reviewer" :: Text)]
    , "project" .= object ["id" .= ("PVT_kwDOC1fJdc4Aq3Wb" :: Text)]
    ]

-- | That change as the writer reads it.
change :: StatusChangeNode
change =
  StatusChangeNode
    { statusAt = Just (UTCTime (fromGregorian 2026 11 19) 34200)
    , statusAutomated = False
    , statusActorType = Just "User"
    , statusActorLogin = Just "a-reviewer"
    , statusProject = Just "PVT_kwDOC1fJdc4Aq3Wb"
    }
