-- | The answers GitHub gives to the board's two GraphQL reads, as records,
-- with the parsers that read them. A field GitHub may leave null is a
-- 'Maybe' here.
module Dfreview.Board.GitHub.Answers
  ( BoardQuery (..)
  , OrgNode (..)
  , ProjectNode (..)
  , FieldNode (..)
  , OptionNode (..)
  , ItemAnswer (..)
  , ItemNode (..)
  , StatusChangeNode (..)
  ) where

import Data.Aeson (FromJSON (..), Value, genericParseJSON, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Object, Parser)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Json (recordOptions)
import GHC.Generics (Generic)

newtype BoardQuery = BoardQuery {queryOrganization :: Maybe OrgNode}
  deriving stock (Eq, Show)

newtype OrgNode = OrgNode {orgProjectV2 :: Maybe ProjectNode}
  deriving stock (Eq, Show)

data ProjectNode = ProjectNode
  { projectNodeId :: Text
  , projectNodeTitle :: Text
  , projectNodeClosed :: Bool
  , projectNodeField :: Maybe FieldNode
  }
  deriving stock (Eq, Show, Generic)

data FieldNode = FieldNode
  { fieldNodeType :: Text
  , fieldNodeId :: Text
  , fieldNodeName :: Text
  , fieldNodeOptions :: [OptionNode]
  }
  deriving stock (Eq, Show)

data OptionNode = OptionNode
  { optionNodeId :: Text
  , optionNodeName :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON BoardQuery where
  parseJSON = withObject "board" $ \o -> BoardQuery <$> o .:? "organization"

instance FromJSON OrgNode where
  parseJSON = withObject "organization" $ \o -> OrgNode <$> o .:? "projectV2"

instance FromJSON ProjectNode where
  parseJSON = genericParseJSON (recordOptions "projectNode")

instance FromJSON OptionNode where
  parseJSON = genericParseJSON (recordOptions "optionNode")

instance FromJSON FieldNode where
  parseJSON = withObject "field" $ \o -> do
    typeName <- o .: "__typename"
    -- A field of another type has no id, name or options in the answer.
    if typeName /= ("ProjectV2SingleSelectField" :: Text)
      then pure FieldNode{fieldNodeType = typeName, fieldNodeId = "", fieldNodeName = "", fieldNodeOptions = []}
      else do
        fieldId <- o .: "id"
        name <- o .: "name"
        options <- o .:? "options" .!= []
        pure FieldNode{fieldNodeType = typeName, fieldNodeId = fieldId, fieldNodeName = name, fieldNodeOptions = options}

data ItemAnswer = ItemAnswer
  { answerRepository :: Text
  , answerState :: Text
  , answerTitle :: Text
  , answerNumber :: Int
  , answerAuthor :: Text
  , answerCreatedAt :: UTCTime
  , answerUpdatedAt :: UTCTime
  , answerUrl :: Text
  , answerLabelsTotal :: Int
  , answerLabels :: [Text]
  , answerItemsTotal :: Int
  , answerItems :: [Maybe ItemNode]
  -- ^ 'Nothing' for an item GitHub returned as null.
  , answerChanges :: [StatusChangeNode]
  }
  deriving stock (Eq, Show)

data ItemNode = ItemNode
  { itemNodeId :: Text
  , itemNodeProject :: Maybe Text
  , itemNodeArchived :: Bool
  , itemNodeStatus :: Maybe Text
  }
  deriving stock (Eq, Show)

data StatusChangeNode = StatusChangeNode
  { statusAt :: Maybe UTCTime
  , statusAutomated :: Bool
  , statusActorType :: Maybe Text
  , statusActorLogin :: Maybe Text
  , statusProject :: Maybe Text
  , statusTo :: Text
  }
  deriving stock (Eq, Show)

-- | The @id@ of a nested object such as @project { id }@, when present.
nestedId :: Maybe Value -> Parser (Maybe Text)
nestedId = maybe (pure Nothing) (withObject "node" (fmap Just . (.: "id")))

instance FromJSON ItemNode where
  parseJSON = withObject "item" $ \o -> do
    itemId <- o .: "id"
    project <- o .:? "project" >>= nestedId
    archived <- o .: "isArchived"
    status <- o .:? "fieldValueByName" >>= maybe (pure Nothing) (withObject "field value" (.:? "name"))
    pure ItemNode{itemNodeId = itemId, itemNodeProject = project, itemNodeArchived = archived, itemNodeStatus = status}

instance FromJSON ItemAnswer where
  parseJSON = withObject "item answer" $ \answer -> do
    o <- answer .: "repository" >>= withObject "repository" (.: "issue")
    repository <- o .: "repository" >>= withObject "repository" (.: "nameWithOwner")
    author <- o .:? "author" >>= maybe (pure "") (withObject "author" (.: "login"))
    (labelsTotal, labels) <- o .: "labels" >>= withObject "labels" (\l -> (,) <$> l .: "totalCount" <*> (l .: "nodes" >>= mapM (withObject "label" (.: "name"))))
    (itemsTotal, items) <- o .: "projectItems" >>= withObject "items" (\i -> (,) <$> i .: "totalCount" <*> (i .: "nodes" >>= traverse (traverse parseJSON)))
    changes <- o .: "timelineItems" >>= withObject "timeline" (\t -> t .: "nodes" >>= traverse (traverse parseJSON))
    state <- o .: "state"
    title <- o .: "title"
    number <- o .: "number"
    createdAt <- o .: "createdAt"
    updatedAt <- o .: "updatedAt"
    url <- o .: "url"
    pure
      ItemAnswer
        { answerRepository = repository
        , answerState = state
        , answerTitle = title
        , answerNumber = number
        , answerAuthor = author
        , answerCreatedAt = createdAt
        , answerUpdatedAt = updatedAt
        , answerUrl = url
        , answerLabelsTotal = labelsTotal
        , answerLabels = labels
        , answerItemsTotal = itemsTotal
        , answerItems = items
        , answerChanges = catMaybes changes
        }

instance FromJSON StatusChangeNode where
  parseJSON = withObject "status change" $ \o -> do
    at <- o .:? "createdAt"
    automated <- o .:? "wasAutomated" .!= False
    actor <- o .:? "actor" :: Parser (Maybe Object)
    actorType <- maybe (pure Nothing) (.:? "__typename") actor
    actorLogin <- maybe (pure Nothing) (.:? "login") actor
    project <- o .:? "project" >>= nestedId
    to <- o .: "status"
    pure
      StatusChangeNode
        { statusAt = at
        , statusAutomated = automated
        , statusActorType = actorType
        , statusActorLogin = actorLogin
        , statusProject = project
        , statusTo = to
        }
