-- | GitHub's answers to the two queries on the Fund's board, shaped as
-- GitHub gives them, for the specs of the code that reads the board and
-- sets a Status on it.
module Dfreview.Board.TestAnswers
  ( boardWith
  , board
  , isStatusWrite
  , statusWrites
  , graphql
  , wholeBoard
  , boardData
  , boardDataWith
  , projectData
  , statusField
  , otherField
  , columns
  , optionId
  , issueData
  , issueDataWith
  , fundBoardId
  , statusFieldId
  , boardItemId
  , item
  , onBoard
  , statusChange
  , person
  , bot
  ) where

import Data.Aeson (FromJSON, Key, Value (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (Pair, parseMaybe)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.StandIn (Answers, Call (..), issueAddress)

-- | The Fund's board on the stand-in, where issue 7 has these project items
-- and Status changes. A write of a Status changes none of the answers.
boardWith :: [Value] -> [Value] -> Answers
boardWith items changes = board (graphql wholeBoard) (graphql (issueData 7 items changes))

-- | The board's queries on the stand-in: the board query gets the first of
-- these answers, the item query the second, and a write of a Status an
-- empty one.
board :: Value -> Value -> Answers
board projectAnswer itemAnswer call
  | isStatusWrite call = (200, graphql (object []))
  | "organization(" `T.isInfixOf` document call = (200, projectAnswer)
  | otherwise = (200, itemAnswer)

-- | Whether a request writes a Status.
isStatusWrite :: Call -> Bool
isStatusWrite call = "mutation" `T.isPrefixOf` document call

-- | The variables of each write of a Status among these requests.
statusWrites :: [Call] -> [Value]
statusWrites calls = [fromMaybe Null (member "variables" call) | call <- calls, isStatusWrite call]

-- | The GraphQL document a request sends.
document :: Call -> Text
document call = fromMaybe "" (member "query" call)

-- | A member of the JSON object a request sends.
member :: FromJSON a => Key -> Call -> Maybe a
member name call = parseMaybe (withObject "request" (.: name)) (callBody call)

-- | A GraphQL answer with this @data@.
graphql :: Value -> Value
graphql answer = object ["data" .= answer]

-- | The @data@ of an answer to the board query for the Fund's board, with
-- every option that @config/board.json@ names.
wholeBoard :: Value
wholeBoard = boardDataWith []

-- | The @data@ of an answer to the board query for the Fund's board, with
-- this field.
boardData :: Value -> Value
boardData field = boardDataWith ["field" .= field]

-- | As 'wholeBoard', with these fields of the project in place of its own.
boardDataWith :: [Pair] -> Value
boardDataWith given = projectData (object (fields <> given))
  where
    fields =
      [ "id" .= fundBoardId
      , "title" .= ("Dev Fund Milestones" :: Text)
      , "closed" .= False
      , "field" .= statusField columns
      ]

-- | The @data@ of an answer to the board query, with this project under the
-- organization, or 'Null' for none.
projectData :: Value -> Value
projectData project = object ["organization" .= object ["projectV2" .= project]]

-- | The board's Status field, with an option of each of these names.
statusField :: [Text] -> Value
statusField names =
  object
    [ "__typename" .= ("ProjectV2SingleSelectField" :: Text)
    , "id" .= statusFieldId
    , "name" .= ("Status" :: Text)
    , "options" .= [object ["id" .= optionId name, "name" .= name] | name <- names]
    ]

-- | A field of another type, of which GitHub sends only the type.
otherField :: Value
otherField = object ["__typename" .= ("ProjectV2Field" :: Text)]

-- | The options of the Status field that @config/board.json@ names.
columns :: [Text]
columns = ["In Progress", "Ready for evidence", "Ready for Milestone Review", "Ready for Vote", "Milestone Approved", "Payment under way", "Done"]

-- | The id of the option of this name.
optionId :: Text -> Text
optionId name = "id of " <> name

-- | The @data@ of an answer to the item query for this issue of the Fund's
-- repository, an open milestone, with these project items and Status
-- changes.
issueData :: Int -> [Value] -> [Value] -> Value
issueData = issueDataWith []

-- | As 'issueData', with these fields of the issue in place of its own.
issueDataWith :: [Pair] -> Int -> [Value] -> [Value] -> Value
issueDataWith given number items changes = object ["repository" .= object ["issue" .= object (fields <> given)]]
  where
    fields =
      [ "number" .= number
      , "state" .= ("OPEN" :: Text)
      , "title" .= ("Milestone 1: Ledger client" :: Text)
      , "createdAt" .= ("2026-11-02T00:00:00Z" :: Text)
      , "updatedAt" .= ("2026-11-20T00:00:00Z" :: Text)
      , "url" .= issueAddress number
      , "author" .= object ["login" .= ("a-grantee" :: Text)]
      , "repository" .= object ["nameWithOwner" .= ("canton-foundation/canton-dev-fund" :: Text)]
      , "labels" .= object ["totalCount" .= (1 :: Int), "nodes" .= [object ["name" .= ("milestone-tracking" :: Text)]]]
      , "projectItems" .= object ["totalCount" .= length items, "nodes" .= items]
      , "timelineItems" .= object ["nodes" .= changes]
      ]

-- | The ids of the Fund's board, of its Status field and of the issue's
-- item on it.
fundBoardId, statusFieldId, boardItemId :: Text
fundBoardId = "PVT_kwDOC1fJdc4Aq3Wb"
statusFieldId = "PVTSSF_lADOC1fJdc4Aq3WbzgjZ2kM"
boardItemId = "PVTI_lADOC1fJdc4Aq3WbzgVb7Ek"

-- | An item of the issue: its id, the id of its project and its Status,
-- when it has one.
item :: Text -> Text -> Maybe Text -> Value
item ident projectId current =
  object
    [ "id" .= ident
    , "isArchived" .= False
    , "project" .= object ["id" .= projectId]
    , "fieldValueByName" .= (status <$> current)
    ]
  where
    status name = object ["name" .= name, "optionId" .= optionId name]

-- | The issue's item on the Fund's board, in this Status.
onBoard :: Text -> Value
onBoard current = item boardItemId fundBoardId (Just current)

-- | A change of the issue's Status to "In Progress": the id of the project,
-- the time, and who made it.
statusChange :: Text -> Text -> Value -> Value
statusChange projectId time actor =
  object
    [ "createdAt" .= time
    , "wasAutomated" .= False
    , "status" .= ("In Progress" :: Text)
    , "actor" .= actor
    , "project" .= object ["id" .= projectId]
    ]

-- | Who made a change of the Status: a person, or the App.
person, bot :: Value
person = object ["__typename" .= ("User" :: Text), "login" .= ("a-reviewer" :: Text)]
bot = object ["__typename" .= ("Bot" :: Text), "login" .= ("dev-fund-reviewer" :: Text)]
