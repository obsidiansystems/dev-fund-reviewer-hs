-- | The Status of the milestone on the Fund's board, read with one GraphQL
-- query.
--
-- The board column @Ready for Vote@ means that the champion reviewed the
-- evidence; it is the first sign of a champion's endorsement. The query
-- reads the issue's Status field now, and the last Status-change events,
-- which say when the column was reached and by whom. A token without
-- Projects read access reads nothing here, and the gates fall back to the
-- comments.
module Dfreview.Gates.Board
  ( BoardMove (..)
  , BoardRead (..)
  , readBoard
  , whyUnread
  , boardProjectUrl
  ) where

import Control.Monad (mfilter)
import Data.Aeson (FromJSON (..), Value, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.List (sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import Dfreview.Config (BoardConfig (..), boardRepository)
import Dfreview.GitHub (GhError (..), GitHub (..), describeError, ghGraphql)

-- | One change of the board Status: from which column to which, when, by
-- whom. 'readBoard' gives the changes oldest first, so that a reader
-- follows the milestone's story.
data BoardMove = BoardMove
  { boardMoveAt :: UTCTime
  , boardMoveBy :: Maybe Text
  , boardMoveFrom :: Maybe Text
  -- ^ 'Nothing' for an item that had no Status before.
  , boardMoveTo :: Text
  }
  deriving (Eq, Show)

-- | What the board read gave. @boardReadable@ is false when the token has
-- no Projects read access, the project is not visible, or the read failed;
-- @boardProblem@ then says why, in words for the review.
data BoardRead = BoardRead
  { boardReadable :: Bool
  , boardProblem :: Maybe Text
  , boardOnBoard :: Bool
  , boardStatus :: Maybe Text
  , boardMoves :: [BoardMove]
  }
  deriving (Eq, Show)

-- | The address of the project on github.com, for the gate's links.
boardProjectUrl :: BoardConfig -> Text
boardProjectUrl c =
  "https://github.com/orgs/" <> boardOrg c <> "/projects/" <> T.pack (show (boardProjectNumber c))

-- | The board fields of one milestone issue, from one query. Never throws:
-- a failed read gives @boardReadable = False@ and the reason.
readBoard :: GitHub -> BoardConfig -> Int -> IO BoardRead
readBoard gh config number = do
  answer <- ghGraphql gh boardQuery (boardVariables config number)
  pure $ case answer of
    Left err -> unread (whyUnread err)
    Right board -> boardOf config number board
  where
    unread problem =
      BoardRead
        { boardReadable = False
        , boardProblem = Just problem
        , boardOnBoard = False
        , boardStatus = Nothing
        , boardMoves = []
        }

-- | Why the board could not be read, in words for the review. The type of
-- a GraphQL error says whether the token lacks the right to read it.
whyUnread :: GhError -> Text
whyUnread err = case err of
  GhFailed why
    | "INSUFFICIENT_SCOPES" `T.isInfixOf` why || "FORBIDDEN" `T.isInfixOf` why ->
        "the token cannot read the board (no Projects read access)"
  _ -> describeError err

-- | The query: the project, then the issue's board item with its Status
-- field and its Status changes.
boardQuery :: Text
boardQuery =
  T.unlines
    [ "query GateBoard($org: String!, $project: Int!, $owner: String!, $repo: String!, $number: Int!, $field: String!) {"
    , "  organization(login: $org) { projectV2(number: $project) { id title } }"
    , "  repository(owner: $owner, name: $repo) {"
    , "    issue(number: $number) {"
    , "      projectItems(first: 50, includeArchived: true) {"
    , "        nodes { project { id } fieldValueByName(name: $field) { ... on ProjectV2ItemFieldSingleSelectValue { name } } }"
    , "      }"
    , "      timelineItems(last: 100, itemTypes: [PROJECT_V2_ITEM_STATUS_CHANGED_EVENT]) {"
    , "        nodes { ... on ProjectV2ItemStatusChangedEvent { createdAt previousStatus status actor { login } project { id } } }"
    , "      }"
    , "    }"
    , "  }"
    , "}"
    ]

boardVariables :: BoardConfig -> Int -> Value
boardVariables config number =
  object
    [ "org" .= boardOrg config
    , "project" .= boardProjectNumber config
    , "owner" .= owner
    , "repo" .= repo
    , "number" .= number
    , "field" .= boardField config
    ]
  where
    -- "owner/name", split on the one slash it holds
    (owner, repo) = case T.splitOn "/" (boardRepository config) of
      (o : r : _) -> (o, r)
      _ -> (boardRepository config, "")

-- Reading the answer ----------------------------------------------------

data BoardAnswer = BoardAnswer
  { answerProject :: Maybe Project
  , answerIssue :: Maybe IssueRead
  }
  deriving Show

data Project = Project
  { projectId :: Text
  , projectTitle :: Text
  }
  deriving Show

data IssueRead = IssueRead
  { readItems :: [ItemNode]
  , readMoves :: [MoveNode]
  }
  deriving Show

data ItemNode = ItemNode
  { itemProject :: Maybe Text
  , itemStatus :: Maybe Text
  }
  deriving Show

data MoveNode = MoveNode
  { moveAt :: Maybe UTCTime
  , moveBy :: Maybe Text
  , moveFrom :: Maybe Text
  , moveTo :: Maybe Text
  , moveProject :: Maybe Text
  }
  deriving Show

instance FromJSON BoardAnswer where
  parseJSON = withObject "board" $ \o -> do
    -- An organization that cannot be resolved, or that the app may not read,
    -- answers null rather than an object. That is the project not being found,
    -- which is a report, and not a parse failure, which is not.
    orgOuter <- o .:? "organization"
    org <- case orgOuter of
      Nothing -> pure Nothing
      Just outer -> outer .:? "projectV2"
    repo <- o .:? "repository"
    issue <- case repo of
      Just value -> value .:? "issue"
      Nothing -> pure Nothing
    pure BoardAnswer{answerProject = org, answerIssue = issue}

instance FromJSON Project where
  parseJSON = withObject "project" $ \o -> do
    ident <- o .: "id"
    title <- o .: "title"
    pure Project{projectId = ident, projectTitle = title}

instance FromJSON IssueRead where
  parseJSON = withObject "issue" $ \o -> do
    items <- o .:? "projectItems" :: Parser (Maybe ItemsNode)
    moves <- o .:? "timelineItems" :: Parser (Maybe TimelineNode)
    pure
      IssueRead
        { readItems = maybe [] itemsNodes items
        , readMoves = maybe [] timelineNodes moves
        }

newtype ItemsNode = ItemsNode [ItemNode]
  deriving Show

itemsNodes :: ItemsNode -> [ItemNode]
itemsNodes (ItemsNode xs) = xs

instance FromJSON ItemsNode where
  parseJSON = withObject "projectItems" $ \o -> ItemsNode <$> (o .:? "nodes" .!= [])

newtype TimelineNode = TimelineNode [MoveNode]
  deriving Show

timelineNodes :: TimelineNode -> [MoveNode]
timelineNodes (TimelineNode xs) = xs

instance FromJSON TimelineNode where
  parseJSON = withObject "timelineItems" $ \o -> TimelineNode <$> (o .:? "nodes" .!= [])

instance FromJSON ItemNode where
  parseJSON = withObject "item" $ \o -> do
    project <- o .:? "project"
    pId <- maybe (pure Nothing) (.:? "id") project
    field <- o .:? "fieldValueByName"
    pure
      ItemNode
        { itemProject = pId
        , itemStatus = fmap fieldValueName field
        }

instance FromJSON FieldValue where
  parseJSON = withObject "field value" $ \o -> FieldValue <$> o .: "name"

newtype FieldValue = FieldValue {fieldValueName :: Text}
  deriving Show

instance FromJSON MoveNode where
  parseJSON = withObject "move" $ \o -> do
    at <- o .:? "createdAt"
    by <- o .:? "actor" >>= maybe (pure Nothing) (withObject "actor" (.:? "login"))
    -- GitHub gives an empty text for an item that had no Status before.
    from <- mfilter (not . T.null) <$> o .:? "previousStatus"
    to <- o .:? "status"
    project <- o .:? "project" >>= maybe (pure Nothing) (withObject "project" (.:? "id"))
    pure MoveNode{moveAt = at, moveBy = by, moveFrom = from, moveTo = to, moveProject = project}

-- | Turn the GraphQL answer into a 'BoardRead', checking the project's
-- title against the configuration so that a renamed project is noticed.
boardOf :: BoardConfig -> Int -> BoardAnswer -> BoardRead
boardOf config number answer =
  case answerProject answer of
    Nothing -> unread "the project is not visible to the token"
    Just project
      | projectTitle project /= boardProjectTitle config ->
          unread
            ( "project "
                <> T.pack (show (boardProjectNumber config))
                <> " of "
                <> boardOrg config
                <> " is \""
                <> projectTitle project
                <> "\", not \""
                <> boardProjectTitle config
                <> "\""
            )
      | otherwise -> case answerIssue answer of
          Nothing -> unread ("issue #" <> T.pack (show number) <> " was not found on the board's side")
          Just issue ->
            let moves =
                  [ BoardMove
                      { boardMoveAt = at
                      , boardMoveBy = moveBy move
                      , boardMoveFrom = moveFrom move
                      , boardMoveTo = to
                      }
                  | move <- readMoves issue
                  , moveProject move == Just (projectId project)
                  , Just to <- [moveTo move]
                  , Just at <- [moveAt move]
                  ]
             in BoardRead
                  { boardReadable = True
                  , boardProblem = Nothing
                  , boardOnBoard = any ((== Just (projectId project)) . itemProject) (readItems issue)
                  , boardStatus = listToMaybe (mapMaybe itemStatus [item | item <- readItems issue, itemProject item == Just (projectId project)])
                  , boardMoves = sortOn boardMoveAt moves
                  }
  where
    unread problem =
      BoardRead
        { boardReadable = False
        , boardProblem = Just problem
        , boardOnBoard = False
        , boardStatus = Nothing
        , boardMoves = []
        }
