-- | The Dev Fund Milestones board, and the one thing the bot may do to it:
-- set the Status of a milestone issue to one of the two columns that ask
-- people to look. This module decides that from what it read, and holds the
-- two reads and the one write as GraphQL. Names in @config/board.json@ are
-- resolved on every run; if one of them does not resolve, nothing is written.
module Dfreview.Board
  ( -- * The decision
    BoardDecision (..)
  , BoardReason (..)
  , BoardView (..)
  , StatusChange (..)
  , decideStatus
  , describeDecision
  , describeReason
    -- * The board, read
  , BoardIds (..)
  , readBoard
  , setStatus
  ) where

import Data.Aeson (FromJSON (..), Value, genericParseJSON, object, withObject, (.:), (.:?), (.!=), (.=))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Config (BoardConfig (..))
import Dfreview.GitHub (GhError, GitHub, Issue (..), describeError, ghGraphql)
import Dfreview.Json (recordOptions)
import Dfreview.Kind (isMilestoneIssue)
import Dfreview.Types.Artifacts (BoardOutcome (..))
import GHC.Generics (Generic)

-- | Why the bot leaves the Status as it is.
data BoardReason
  = -- | The run's outcome moves no column.
    NoTarget
  | -- | The configured target is not one the bot may set.
    TargetNotAllowed
  | IssueClosed
  | NotMilestoneIssue
  | -- | The issue has no item on the board. The bot never adds one.
    NotOnBoard
  | ItemArchived
  | -- | The current Status is one the bot never changes.
    StatusForbidden
  | -- | The current Status is not one the bot may change.
    StatusNotAllowed
  | -- | The item already has the target Status.
    AlreadySet
  | -- | A person moved the item after the bot last wrote, and the report
    -- has not changed since. Their move stands.
    SetByPerson
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | One change of the item's Status on the board.
data StatusChange = StatusChange
  { statusChangeAt :: UTCTime
  , statusChangeBy :: Maybe Text
  -- ^ The login the timeline names, when it names one.
  , statusChangeByBot :: Bool
  -- ^ The bot, or the board's own automation, made the change.
  , statusChangeAutomated :: Bool
  }
  deriving stock (Eq, Show)

-- | What the reads got of the issue, its item and the history that matters.
data BoardView = BoardView
  { viewIssueOpen :: Bool
  , viewMilestoneIssue :: Bool
  , viewOnBoard :: Bool
  , viewArchived :: Bool
  , viewCurrentStatus :: Maybe Text
  -- ^ 'Nothing' for an item with no Status.
  , viewLastStatusChange :: Maybe StatusChange
  , viewBotWroteAt :: Maybe UTCTime
  -- ^ When the bot or the board's automation last changed the Status.
  , viewReportChangedAt :: Maybe UTCTime
  -- ^ When the delivery report was last posted or edited. The writer fills
  -- this from @final.json@; 'Nothing' counts as unchanged.
  }
  deriving stock (Eq, Show)

-- | What to do with the item.
data BoardDecision
  = -- | Write this option's name into the Status field.
    SetStatus Text
  | -- | Write nothing, and say why.
    Leave BoardReason
  deriving stock (Eq, Show)

-- | The name of the configured outcome's column.
outcomeName :: BoardOutcome -> Text
outcomeName outcome = case outcome of
  EvidenceIncomplete -> "evidence-incomplete"
  ReviewPosted -> "review-posted"

-- | The column a run's outcome asks for, when the config names one.
targetOf :: BoardConfig -> BoardOutcome -> Maybe Text
targetOf config outcome = Map.lookup (outcomeName outcome) (boardTargets config)

-- | Whether a person's change still stands: the latest Status change was
-- theirs, after the bot's last write, and the report has not changed since.
personMoveStands :: BoardView -> Bool
personMoveStands view = case viewLastStatusChange view of
  Nothing -> False
  Just change
    | statusChangeByBot change || statusChangeAutomated change -> False
    | not (afterBot change) -> False
    | otherwise -> not (reportChangedAfter change)
    where
      afterBot move = maybe True (< statusChangeAt move) (viewBotWroteAt view)
      reportChangedAfter move = maybe False (> statusChangeAt move) (viewReportChangedAt view)

-- | The one transition the bot makes. Every refusal comes before every write.
decideStatus :: BoardConfig -> BoardView -> Maybe BoardOutcome -> BoardDecision
decideStatus config view outcome = case outcome >>= targetOf config of
  Nothing -> Leave NoTarget
  Just target
    | target `elem` boardForbidden config -> Leave TargetNotAllowed
    | not (viewIssueOpen view) -> Leave IssueClosed
    | not (viewMilestoneIssue view) -> Leave NotMilestoneIssue
    | not (viewOnBoard view) -> Leave NotOnBoard
    | viewArchived view -> Leave ItemArchived
    | isForbidden (viewCurrentStatus view) -> Leave StatusForbidden
    | not (mayChange (viewCurrentStatus view)) -> Leave StatusNotAllowed
    | viewCurrentStatus view == Just target -> Leave AlreadySet
    | personMoveStands view -> Leave SetByPerson
    | otherwise -> SetStatus target
  where
    isForbidden current = maybe False (`elem` boardForbidden config) current
    mayChange current = current `elem` boardMayChangeFrom config

-- | The reason in words, as @publish.json@ records it.
describeReason :: BoardReason -> Text
describeReason reason = case reason of
  NoTarget -> "the run moves no column"
  TargetNotAllowed -> "the column the run asks for is not one the bot may set"
  IssueClosed -> "the issue is closed"
  NotMilestoneIssue -> "the issue is not a milestone issue"
  NotOnBoard -> "the issue has no item on the board, and the bot does not add items"
  ItemArchived -> "the item is archived"
  StatusForbidden -> "the item's Status is one the bot never changes"
  StatusNotAllowed -> "the bot does not change the item's Status from where it is"
  AlreadySet -> "the item already has that Status"
  SetByPerson -> "a person changed the Status after the bot last wrote, and the report has not changed since"

-- | The decision in words, for the record of a publish.
describeDecision :: BoardDecision -> Text
describeDecision decision = case decision of
  SetStatus target -> "set the Status to \"" <> target <> "\""
  Leave reason -> "left the Status as it is: " <> describeReason reason

-- ---------------------------------------------------------------------------
-- Reading the board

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

-- | The organization's project, its Status field and every option name the
-- config uses. A missing piece is an error in words, never a guess.
readBoard :: GitHub -> BoardConfig -> Int -> IO (Either Text (BoardIds, BoardView))
readBoard gh config issue = do
  projectAnswer <- ghGraphql gh boardQuery (object ["org" .= boardOrg config, "number" .= boardProjectNumber config, "field" .= boardField config])
  case projectAnswer of
    Left err -> pure (Left (describeError err))
    Right answer -> case projectOf config answer of
      Left why -> pure (Left why)
      Right (project, options) -> do
        itemAnswer <- ghGraphql gh itemQuery (object ["owner" .= owner, "repo" .= repo, "number" .= issue, "field" .= boardField config])
        pure $ do
          issueAnswer <- either (Left . describeError) Right itemAnswer
          item <- itemOf config project issue issueAnswer
          let ids = BoardIds (projectNodeId project) (maybe "" fieldNodeId (projectNodeField project)) (itemNodeId <$> item) issue options
          pure (ids, viewOf project issueAnswer item)
  where
    (owner, repo) = repositoryParts config

-- | The owner and name of the Fund's repository.
repositoryParts :: BoardConfig -> (Text, Text)
repositoryParts config = case T.splitOn "/" (boardRepository config) of
  [owner, repo] -> (owner, repo)
  _ -> ("", "")

-- | The project node after every configured name has resolved to exactly one option.
projectOf :: BoardConfig -> BoardQuery -> Either Text (ProjectNode, Map Text Text)
projectOf config answer = do
  project <- case queryOrganization answer >>= orgProjectV2 of
    Nothing -> Left ("project " <> T.pack (show (boardProjectNumber config)) <> " of " <> boardOrg config <> " was not found")
    Just project -> Right project
  if projectNodeTitle project /= boardProjectTitle config
    then Left ("the project is \"" <> projectNodeTitle project <> "\", not \"" <> boardProjectTitle config <> "\"")
    else pure ()
  if projectNodeClosed project
    then Left "the project is closed"
    else pure ()
  field <- maybe (Left ("the project has no single-select field \"" <> boardField config <> "\"")) Right (projectNodeField project)
  if fieldNodeType field /= "ProjectV2SingleSelectField" || fieldNodeName field /= boardField config
    then Left ("the project has no single-select field \"" <> boardField config <> "\"")
    else pure ()
  options <- resolveOptions config field
  pure (project, options)

-- | Every configured name, and how many options carry it. Anything but one is
-- unresolved: a name that is missing, or one that is ambiguous, writes nothing.
resolveOptions :: BoardConfig -> FieldNode -> Either Text (Map Text Text)
resolveOptions config field = Map.fromList <$> mapM resolve names
  where
    names = unique (Map.elems (boardTargets config) <> boardForbidden config <> catMaybes (boardMayChangeFrom config))
    resolve name = case filter ((== name) . optionNodeName) (fieldNodeOptions field) of
      [option] -> Right (name, optionNodeId option)
      hits -> Left ("the field \"" <> boardField config <> "\" has " <> T.pack (show (length hits)) <> " options named \"" <> name <> "\"")
    unique = foldr (\x xs -> if x `elem` xs then xs else x : xs) []

-- | The issue's item on this project, once the issue itself passes its checks.
itemOf :: BoardConfig -> ProjectNode -> Int -> ItemAnswer -> Either Text (Maybe ItemNode)
itemOf config project issue answer = do
  if T.toLower (answerRepository answer) /= T.toLower (boardRepository config)
    then Left ("the issue is in " <> answerRepository answer)
    else pure ()
  if answerLabelsTotal answer > length (answerLabels answer)
    then Left "the labels of the issue did not fit in one page"
    else pure ()
  let onBoard = [item | Just item <- answerItems answer, itemNodeProject item == Just (projectNodeId project)]
  case onBoard of
    [item] -> Right (Just item)
    [] -> do
      if answerItemsTotal answer > length (answerItems answer)
        then Left "the project items of the issue did not fit in one page"
        else pure ()
      if any isNothing (answerItems answer)
        then Left ("an item of #" <> T.pack (show issue) <> " could not be read, and it may be the one on the project")
        else Right Nothing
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

-- | What the issue and its history give the decision.
viewOf :: ProjectNode -> ItemAnswer -> Maybe ItemNode -> BoardView
viewOf project answer item =
  BoardView
    { viewIssueOpen = answerState answer == "OPEN"
    , viewMilestoneIssue = isMilestoneIssue (issueOfAnswer answer)
    , viewOnBoard = maybe False (const True) item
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
  if statusProject node /= Just (projectNodeId project) then Nothing else Just (StatusChange at (statusActorLogin node) (botActor node) (statusAutomated node))

-- | Whether a Status change's actor is a bot account, or the board's own automation.
botActor :: StatusChangeNode -> Bool
botActor node =
  statusActorType node == Just "Bot"
    || maybe False (\login -> T.toLower (bareLogin login) == "github-project-automation") (statusActorLogin node)

bareLogin :: Text -> Text
bareLogin login = maybe login id (T.stripSuffix "[bot]" (T.toLower login))

-- ---------------------------------------------------------------------------
-- The one write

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
itemStatusNow gh config ids = do
  answer <- ghGraphql gh itemQuery (object ["owner" .= owner, "repo" .= repo, "number" .= idsIssue ids, "field" .= boardField config])
  pure $ case answer of
    Left err -> Left (describeError err)
    Right item ->
      let onBoard = [node | Just node <- answerItems item, itemNodeProject node == Just (idsProject ids)]
       in Right (listToMaybe onBoard >>= itemNodeStatus)
  where
    (owner, repo) = repositoryParts config

-- ---------------------------------------------------------------------------
-- GraphQL

boardQuery :: Text
boardQuery =
  "query($org: String!, $number: Int!, $field: String!) { organization(login: $org) { projectV2(number: $number) { id title closed field(name: $field) { __typename ... on ProjectV2SingleSelectField { id name options { id name } } } } } }"

itemQuery :: Text
itemQuery =
  "query($owner: String!, $repo: String!, $number: Int!, $field: String!) { repository(owner: $owner, name: $repo) { issue(number: $number) { number state title createdAt updatedAt url author { login } repository { nameWithOwner } labels(first: 100) { totalCount nodes { name } } projectItems(first: 100, includeArchived: true) { totalCount nodes { id isArchived project { id } fieldValueByName(name: $field) { ... on ProjectV2ItemFieldSingleSelectValue { name optionId } } } } timelineItems(last: 100, itemTypes: [PROJECT_V2_ITEM_STATUS_CHANGED_EVENT]) { pageInfo { hasPreviousPage } nodes { ... on ProjectV2ItemStatusChangedEvent { createdAt wasAutomated actor { __typename login } project { id } } } } } } }"

setStatusMutation :: Text
setStatusMutation =
  "mutation($project: ID!, $item: ID!, $field: ID!, $option: String!) { updateProjectV2ItemFieldValue(input: { projectId: $project, itemId: $item, fieldId: $field, value: { singleSelectOptionId: $option } }) { projectV2Item { id } } }"

-- ---------------------------------------------------------------------------
-- The answers

data BoardQuery = BoardQuery {queryOrganization :: Maybe OrgNode}

data OrgNode = OrgNode {orgProjectV2 :: Maybe ProjectNode}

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
  parseJSON = withObject "field" $ \o ->
    FieldNode <$> o .: "__typename" <*> o .: "id" <*> o .: "name" <*> (o .:? "options" .!= [])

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

instance FromJSON ItemNode where
  parseJSON = withObject "item" $ \o -> do
    project <- o .:? "project" >>= maybe (pure Nothing) (withObject "project" (fmap Just . (.: "id")))
    status <- o .:? "fieldValueByName" >>= maybe (pure Nothing) statusName
    ItemNode <$> o .: "id" <*> pure project <*> o .: "isArchived" <*> pure status
    where
      statusName value = withObject "field value" (.:? "name") value

instance FromJSON ItemAnswer where
  parseJSON = withObject "issue" $ \o -> do
    repository <- o .: "repository" >>= withObject "repository" (.: "nameWithOwner")
    author <- o .:? "author" >>= maybe (pure "") (withObject "author" (.: "login"))
    labels <- o .: "labels" >>= withObject "labels" (\l -> (,) <$> l .: "totalCount" <*> (l .: "nodes" >>= mapM (withObject "label" (.: "name"))))
    items <- o .: "projectItems" >>= withObject "items" (\i -> (,) <$> i .: "totalCount" <*> (i .: "nodes" >>= mapM maybeNode))
    changes <- o .: "timelineItems" >>= withObject "timeline" (\t -> t .: "nodes" >>= mapM maybeChange)
    ItemAnswer
      <$> pure repository
      <*> o .: "state"
      <*> o .: "title"
      <*> o .: "number"
      <*> pure author
      <*> o .: "createdAt"
      <*> o .: "updatedAt"
      <*> o .: "url"
      <*> pure (fst labels)
      <*> pure (snd labels)
      <*> pure (fst items)
      <*> pure (snd items)
      <*> pure (mapMaybe id changes)
    where
      maybeNode value = case value of
        Nothing -> pure Nothing
        Just node -> Just <$> parseJSON node
      maybeChange value = case value of
        Nothing -> pure Nothing
        Just node -> Just <$> parseJSON node

instance FromJSON StatusChangeNode where
  parseJSON = withObject "status change" $ \o -> do
    actor <- o .:? "actor" >>= maybe (pure Nothing) (\a -> fmap Just (withObject "actor" (\x -> (,) <$> x .:? "login" <*> x .:? "__typename") a))
    project <- o .:? "project" >>= maybe (pure Nothing) (withObject "project" (fmap Just . (.: "id")))
    StatusChangeNode
      <$> o .:? "createdAt"
      <*> (o .:? "wasAutomated" .!= False)
      <*> pure (snd =<< actor)
      <*> pure (fst =<< actor)
      <*> pure project
