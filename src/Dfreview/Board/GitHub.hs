-- | The board as GitHub holds it: two GraphQL reads, which give the ids a
-- write needs and the 'BoardView' the decision reads, and the one write.
-- Every name in @config/board.json@ is resolved on every run; if one of
-- them does not resolve, the read fails and nothing is written.
module Dfreview.Board.GitHub
  ( BoardIds (..)
  , readBoard
  , setStatus
  ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), Value, genericParseJSON, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Object, Parser)
import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Board (BoardView (..), StatusChange (..))
import Dfreview.Config (BoardConfig (..))
import Dfreview.GitHub (GhError, GitHub, Issue (..), describeError, ghGraphql)
import Dfreview.Json (recordOptions)
import Dfreview.Kind (isMilestoneIssue)
import GHC.Generics (Generic)

-- | The ids a run resolved: the project, the field, the item, and the id of
-- every option the config names. The item is 'Nothing' when the issue is not
-- on the board; a write is never attempted then.
data BoardIds = BoardIds
  { idsProject :: Text
  -- ^ The project the item is on.
  , idsField :: Text
  -- ^ The Status field to write.
  , idsItem :: Maybe Text
  -- ^ The item to write, when the issue has one.
  , idsIssue :: Int
  -- ^ The issue the item belongs to, for the read-back.
  , idsOptions :: Map Text Text
  -- ^ Option name to option id, for every name the config uses.
  }
  deriving stock (Eq, Show)

-- | The organization's project, its Status field, every option name the
-- config uses, and the issue's item. A missing piece is an error in words,
-- never a guess.
readBoard :: GitHub -> BoardConfig -> Int -> IO (Either Text (BoardIds, BoardView))
readBoard gh config issue = case repositoryParts config of
  Nothing -> pure (Left ("the board's repository \"" <> boardRepository config <> "\" is not owner/name"))
  Just (owner, repo) -> do
    projectAnswer <- ghGraphql gh boardQuery (object ["org" .= boardOrg config, "number" .= boardProjectNumber config, "field" .= boardField config])
    case either (Left . describeError) (projectOf config) projectAnswer of
      Left why -> pure (Left why)
      Right (project, field, options) -> do
        itemAnswer <- ghGraphql gh itemQuery (object ["owner" .= owner, "repo" .= repo, "number" .= issue, "field" .= boardField config])
        pure $ do
          answer <- either (Left . describeError) Right itemAnswer
          item <- itemOf config project issue answer
          let ids =
                BoardIds
                  { idsProject = projectNodeId project
                  , idsField = fieldNodeId field
                  , idsItem = itemNodeId <$> item
                  , idsIssue = issue
                  , idsOptions = options
                  }
          pure (ids, viewOf project answer item)

-- | The owner and name of the Fund's repository.
repositoryParts :: BoardConfig -> Maybe (Text, Text)
repositoryParts config = case T.splitOn "/" (boardRepository config) of
  [owner, repo] | not (T.null owner), not (T.null repo) -> Just (owner, repo)
  _ -> Nothing

-- | The project, its Status field, and every configured name resolved to
-- exactly one option.
projectOf :: BoardConfig -> BoardQuery -> Either Text (ProjectNode, FieldNode, Map Text Text)
projectOf config answer = do
  project <- case queryOrganization answer >>= orgProjectV2 of
    Nothing -> Left ("project " <> T.pack (show (boardProjectNumber config)) <> " of " <> boardOrg config <> " was not found")
    Just project -> Right project
  when (projectNodeTitle project /= boardProjectTitle config) $
    Left ("the project is \"" <> projectNodeTitle project <> "\", not \"" <> boardProjectTitle config <> "\"")
  when (projectNodeClosed project) $ Left "the project is closed"
  let noField = "the project has no single-select field \"" <> boardField config <> "\""
  field <- maybe (Left noField) Right (projectNodeField project)
  when (fieldNodeType field /= "ProjectV2SingleSelectField" || fieldNodeName field /= boardField config) $ Left noField
  options <- resolveOptions config field
  pure (project, field, options)

-- | Every configured name, and how many options carry it. Anything but one is
-- unresolved: a name that is missing, or one that is ambiguous, writes nothing.
resolveOptions :: BoardConfig -> FieldNode -> Either Text (Map Text Text)
resolveOptions config field = Map.fromList <$> mapM resolve names
  where
    names = nub (Map.elems (boardTargets config) <> boardForbidden config <> catMaybes (boardMayChangeFrom config))
    resolve name = case filter ((== name) . optionNodeName) (fieldNodeOptions field) of
      [option] -> Right (name, optionNodeId option)
      hits -> Left ("the field \"" <> boardField config <> "\" has " <> T.pack (show (length hits)) <> " options named \"" <> name <> "\"")

-- | The issue's item on this project, once the issue itself passes its checks.
itemOf :: BoardConfig -> ProjectNode -> Int -> ItemAnswer -> Either Text (Maybe ItemNode)
itemOf config project issue answer = do
  when (T.toLower (answerRepository answer) /= T.toLower (boardRepository config)) $
    Left ("the issue is in " <> answerRepository answer)
  when (answerLabelsTotal answer > length (answerLabels answer)) $
    Left "the labels of the issue did not fit in one page"
  let onBoard = [item | Just item <- answerItems answer, itemNodeProject item == Just (projectNodeId project)]
  case onBoard of
    [item] -> Right (Just item)
    [] -> do
      when (answerItemsTotal answer > length (answerItems answer)) $
        Left "the project items of the issue did not fit in one page"
      unless (all isJust (answerItems answer)) $
        Left ("an item of #" <> T.pack (show issue) <> " could not be read, and it may be the one on the project")
      Right Nothing
    _ -> Left ("the issue has " <> T.pack (show (length onBoard)) <> " items on the board")

-- | The issue record the trigger's rule reads.
issueOfAnswer :: ItemAnswer -> Issue
issueOfAnswer answer =
  Issue
    { issueNumber = answerNumber answer
    , issueTitle = answerTitle answer
    , issueBody = ""
    , issueOpen = answerState answer == "OPEN"
    , issueAuthor = answerAuthor answer
    , issueLabels = answerLabels answer
    , issueAssignees = []
    , issueIsPull = False
    , issueCreatedAt = answerCreatedAt answer
    , issueUpdatedAt = answerUpdatedAt answer
    , issueClosedAt = Nothing
    , issueUrl = answerUrl answer
    }

-- | What the issue and its history give the decision. The read sees the
-- last 100 Status changes; when the bot's last write is older than that,
-- 'viewBotWroteAt' is 'Nothing' and a person's later move stands, which is
-- the cautious reading.
viewOf :: ProjectNode -> ItemAnswer -> Maybe ItemNode -> BoardView
viewOf project answer item =
  BoardView
    { viewIssueOpen = answerState answer == "OPEN"
    , viewMilestoneIssue = isMilestoneIssue (issueOfAnswer answer)
    , viewOnBoard = isJust item
    , viewArchived = maybe False itemNodeArchived item
    , viewCurrentStatus = item >>= itemNodeStatus
    , viewLastStatusChange = lastChange
    , viewBotWroteAt = statusChangeAt <$> lastBotChange
    , viewReportChangedAt = Nothing
    }
  where
    changes = sortOn statusChangeAt (mapMaybe (toChange project) (answerChanges answer))
    lastChange = listToMaybe (reverse changes)
    lastBotChange = listToMaybe (reverse (filter botChange changes))
    botChange change = statusChangeByBot change || statusChangeAutomated change

-- | One timeline event as a change on this project, when it has a time.
toChange :: ProjectNode -> StatusChangeNode -> Maybe StatusChange
toChange project node = do
  at <- statusAt node
  if statusProject node /= Just (projectNodeId project)
    then Nothing
    else
      Just
        StatusChange
          { statusChangeAt = at
          , statusChangeBy = statusActorLogin node
          , statusChangeByBot = botActor node
          , statusChangeAutomated = statusAutomated node
          }

-- | Whether a Status change's actor is a bot account (any GitHub App,
-- this bot's included), or the board's own automation.
botActor :: StatusChangeNode -> Bool
botActor node =
  statusActorType node == Just "Bot"
    || maybe False ((== "github-project-automation") . bareLogin) (statusActorLogin node)
  where
    bareLogin login = let lower = T.toLower login in fromMaybe lower (T.stripSuffix "[bot]" lower)

-- | Set the Status to the named option, then read it back. The read-back
-- decides: GitHub may answer an error after it applied the write.
setStatus :: GitHub -> BoardConfig -> BoardIds -> Text -> IO (Either Text ())
setStatus gh config ids target = case (idsItem ids, Map.lookup target (idsOptions ids)) of
  (Just item, Just option) -> do
    sent <- ghGraphql gh setStatusMutation (object ["project" .= idsProject ids, "item" .= item, "field" .= idsField ids, "option" .= option]) :: IO (Either GhError Value)
    readBack <- itemStatusNow gh config ids
    pure $ case readBack of
      Right (Just name) | name == target -> Right ()
      Right other -> Left $ case (other, sent) of
        (Nothing, Left err) -> describeError err <> "; the Status does not read back as the target"
        (Nothing, Right _) -> "the Status reads as no option after the write"
        (Just name, _) -> "the Status reads \"" <> name <> "\" after the write"
      Left why -> Left why
  _ -> pure (Left "the item or the option is not known, so nothing was written")

-- | The Status of the item, as it reads now.
itemStatusNow :: GitHub -> BoardConfig -> BoardIds -> IO (Either Text (Maybe Text))
itemStatusNow gh config ids = case repositoryParts config of
  Nothing -> pure (Left "the board's repository is not owner/name")
  Just (owner, repo) -> do
    answer <- ghGraphql gh itemQuery (object ["owner" .= owner, "repo" .= repo, "number" .= idsIssue ids, "field" .= boardField config])
    pure $ case answer of
      Left err -> Left (describeError err)
      Right item ->
        let onBoard = [node | Just node <- answerItems item, itemNodeProject node == Just (idsProject ids)]
         in Right (listToMaybe onBoard >>= itemNodeStatus)

-- ---------------------------------------------------------------------------
-- GraphQL

boardQuery :: Text
boardQuery =
  "query($org: String!, $number: Int!, $field: String!) { organization(login: $org) { projectV2(number: $number) { id title closed field(name: $field) { __typename ... on ProjectV2SingleSelectField { id name options { id name } } } } } }"

itemQuery :: Text
itemQuery =
  "query($owner: String!, $repo: String!, $number: Int!, $field: String!) { repository(owner: $owner, name: $repo) { issue(number: $number) { number state title createdAt updatedAt url author { login } repository { nameWithOwner } labels(first: 100) { totalCount nodes { name } } projectItems(first: 100, includeArchived: true) { totalCount nodes { id isArchived project { id } fieldValueByName(name: $field) { ... on ProjectV2ItemFieldSingleSelectValue { name optionId } } } } timelineItems(last: 100, itemTypes: [PROJECT_V2_ITEM_STATUS_CHANGED_EVENT]) { nodes { ... on ProjectV2ItemStatusChangedEvent { createdAt wasAutomated actor { __typename login } project { id } } } } } } }"

setStatusMutation :: Text
setStatusMutation =
  "mutation($project: ID!, $item: ID!, $field: ID!, $option: String!) { updateProjectV2ItemFieldValue(input: { projectId: $project, itemId: $item, fieldId: $field, value: { singleSelectOptionId: $option } }) { projectV2Item { id } } }"

-- ---------------------------------------------------------------------------
-- The answers

newtype BoardQuery = BoardQuery {queryOrganization :: Maybe OrgNode}

newtype OrgNode = OrgNode {orgProjectV2 :: Maybe ProjectNode}

data ProjectNode = ProjectNode
  { projectNodeId :: Text
  , projectNodeTitle :: Text
  , projectNodeClosed :: Bool
  , projectNodeField :: Maybe FieldNode
  }
  deriving stock (Generic)

data FieldNode = FieldNode
  { fieldNodeType :: Text
  , fieldNodeId :: Text
  , fieldNodeName :: Text
  , fieldNodeOptions :: [OptionNode]
  }

data OptionNode = OptionNode
  { optionNodeId :: Text
  , optionNodeName :: Text
  }
  deriving stock (Generic)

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
      then pure FieldNode {fieldNodeType = typeName, fieldNodeId = "", fieldNodeName = "", fieldNodeOptions = []}
      else do
        fieldId <- o .: "id"
        name <- o .: "name"
        options <- o .:? "options" .!= []
        pure FieldNode {fieldNodeType = typeName, fieldNodeId = fieldId, fieldNodeName = name, fieldNodeOptions = options}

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

data ItemNode = ItemNode
  { itemNodeId :: Text
  , itemNodeProject :: Maybe Text
  , itemNodeArchived :: Bool
  , itemNodeStatus :: Maybe Text
  }

data StatusChangeNode = StatusChangeNode
  { statusAt :: Maybe UTCTime
  , statusAutomated :: Bool
  , statusActorType :: Maybe Text
  , statusActorLogin :: Maybe Text
  , statusProject :: Maybe Text
  }

-- | The @id@ of a nested object such as @project { id }@, when present.
nestedId :: Maybe Value -> Parser (Maybe Text)
nestedId = maybe (pure Nothing) (withObject "node" (fmap Just . (.: "id")))

instance FromJSON ItemNode where
  parseJSON = withObject "item" $ \o -> do
    itemId <- o .: "id"
    project <- o .:? "project" >>= nestedId
    archived <- o .: "isArchived"
    status <- o .:? "fieldValueByName" >>= maybe (pure Nothing) (withObject "field value" (.:? "name"))
    pure ItemNode {itemNodeId = itemId, itemNodeProject = project, itemNodeArchived = archived, itemNodeStatus = status}

instance FromJSON ItemAnswer where
  parseJSON = withObject "issue" $ \o -> do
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
    pure
      StatusChangeNode
        { statusAt = at
        , statusAutomated = automated
        , statusActorType = actorType
        , statusActorLogin = actorLogin
        , statusProject = project
        }
