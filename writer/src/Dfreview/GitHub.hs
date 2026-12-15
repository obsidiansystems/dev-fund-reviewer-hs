{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- | Reading GitHub's REST and GraphQL APIs, and the few writes the writer
-- makes. One function per kind of request; the records hold only the
-- fields the bot reads.
module Dfreview.GitHub
  ( -- * The client
    GitHub (..)
  , newGitHub
  , gitHubWithToken
  , GhError (..)
  , describeError

  , HasGithubRead
  , HasGithubWrite

    -- * Requests
  , ghGet
  , ghGetAll
  , ghPost
  , ghPatch
  , ghGraphqlRead
  , ghGraphqlWrite
  , ghRaw
  , ghExists

    -- * Issues, comments and pull requests
  , Issue (..)
  , Comment (..)
  , PullState (..)
  , Pull (..)
  , getIssue
  , getComments
  , getPull
  , isBotLogin
  ) where

import Control.Exception (SomeException, try)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Writer (WriterT, lift)
import Data.Aeson (FromJSON (..), ToJSON, Value, eitherDecode', encode, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.ByteString.Lazy qualified as BL
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Network.HTTP.Client qualified as Client
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (Method, statusCode)
import System.Environment (lookupEnv)

data GitHub = GitHub
  { gitHubManager :: Client.Manager
  , gitHubReadOnlyToken :: Maybe Text
  , gitHubToken :: Maybe Text
  }

-- | A client with the token of @GITHUB_TOKEN@ or @GH_TOKEN@, if either is set.
newGitHub :: IO GitHub
newGitHub = do
  token <- firstSet ["GITHUB_TOKEN", "GH_TOKEN"]
  readOnlyToken <- firstSet ["GITHUB_READONLY_TOKEN", "GH_READ_TOKEN"]
  manager <- newTlsManager
  pure GitHub{gitHubManager = manager, gitHubReadOnlyToken = T.pack <$> readOnlyToken, gitHubToken = T.pack <$> token}
  where
    firstSet [] = pure Nothing
    firstSet (name : rest) = lookupEnv name >>= maybe (firstSet rest) (\v -> if null v then firstSet rest else pure (Just v))

-- | A client that sends this token with every request.
gitHubWithToken :: MonadIO m => Text -> m GitHub
gitHubWithToken token = do
  manager <- liftIO $ newTlsManager
  pure GitHub{gitHubManager = manager, gitHubReadOnlyToken = Nothing, gitHubToken = Just token}

data GhError
  = -- | 404 or 410. GitHub also answers this way for a private repository.
    GhNotFound
  | -- | Any other answer that is not a success, with its body's first words.
    GhStatus Int Text
  | -- | The request could not be made or its answer not read.
    GhFailed Text
  deriving stock (Eq, Show)

-- | The error in words, for a check's detail or a job's log.
describeError :: GhError -> Text
describeError = \case
  GhNotFound -> "GitHub does not have it, or does not show it to the bot"
  GhStatus code body -> "GitHub answered " <> T.pack (show code) <> ": " <> body
  GhFailed why -> "the read from GitHub failed: " <> why

-- | One request to @https://api.github.com/<path>@.
-- Inner implementation function for the IO instance; not exported.
request :: FromJSON a => GitHub -> Method -> Text -> Maybe BL.ByteString -> IO (Either GhError a)
request gh method path body = requestUrl gh method ("https://api.github.com/" <> T.dropWhile (== '/') path) body

requestUrl :: FromJSON a => GitHub -> Method -> Text -> Maybe BL.ByteString -> IO (Either GhError a)
requestUrl gh method url body = do
  outcome <- try $ do
    initial <- Client.parseRequest (T.unpack url)
    let req =
          initial
            { Client.method = method
            , Client.requestHeaders =
                [ ("Accept", "application/vnd.github+json")
                , ("X-GitHub-Api-Version", "2022-11-28")
                , ("User-Agent", "dev-fund-reviewer")
                ]
                  <> [("Authorization", "Bearer " <> TE.encodeUtf8 token) | Just token <- [gitHubToken gh]]
            , Client.requestBody = maybe mempty Client.RequestBodyLBS body
            , Client.responseTimeout = Client.responseTimeoutMicro 30_000_000
            }
    Client.httpLbs req (gitHubManager gh)
  pure $ case outcome of
    Left (err :: SomeException) -> Left (GhFailed (T.pack (takeWhile (/= '\n') (show err))))
    Right response -> decodeAnswer (statusCode (Client.responseStatus response)) (Client.responseBody response)
  where
    decodeAnswer code bytes
      | code == 404 || code == 410 = Left GhNotFound
      | code < 200 || code >= 300 = Left (GhStatus code (T.take 200 (TE.decodeUtf8Lenient (BL.toStrict bytes))))
      | otherwise = either (Left . GhFailed . T.pack) Right (eitherDecode' (if BL.null bytes then "null" else bytes))

class HasGithubRead m where
  ghGet :: FromJSON a => GitHub -> Text -> m (Either GhError a)
  ghGetAll :: FromJSON a => GitHub -> Int -> Text -> m (Either GhError [a])
  ghRaw :: GitHub -> Text -> Text -> FilePath -> m (Either GhError Text)
  ghGraphqlRead :: FromJSON a => GitHub -> Text -> Value -> m (Either GhError a)


-- | Remove at some point in favor of an explicit newtype.
instance HasGithubRead IO where
  -- | @ghGet gh "repos/owner/name/issues/7"@
  ghGet gh path = request gh "GET" path Nothing

  -- | Every page of a list, 100 entries a page, up to a number of pages. A
  -- list that is longer than that is an error, never a partial answer: a
  -- check must not pass for the part of a list the bot did not read.
  ghGetAll gh maxPages path = go 1 []
    where
      separator = if T.any (== '?') path then "&" else "?"
      go page acc
        | page > maxPages = pure (Left (GhFailed ("the list " <> path <> " is longer than " <> T.pack (show maxPages) <> " pages")))
        | otherwise = do
            answer <- ghGet gh (path <> separator <> "per_page=100&page=" <> T.pack (show page))
            case answer of
              Left err -> pure (Left err)
              Right entries
                | length entries < 100 -> pure (Right (acc <> entries))
                | otherwise -> go (page + 1) (acc <> entries)

  -- | A file of a repository at a commit, branch or tag, as text.
  ghRaw gh repo ref path = do
    outcome <- try $ do
      req <- Client.parseRequest (T.unpack ("https://raw.githubusercontent.com/" <> repo <> "/" <> ref <> "/" <> T.pack path))
      Client.httpLbs req{Client.requestHeaders = [("User-Agent", "dev-fund-reviewer")]} (gitHubManager gh)
    pure $ case outcome of
      Left (err :: SomeException) -> Left (GhFailed (T.pack (takeWhile (/= '\n') (show err))))
      Right response -> case statusCode (Client.responseStatus response) of
        200 -> Right (TE.decodeUtf8Lenient (BL.toStrict (Client.responseBody response)))
        404 -> Left GhNotFound
        code -> Left (GhStatus code "")

  -- | A GraphQL query or mutation. The answer is the @data@ member; an
  -- answer with @errors@ is a failure.
  ghGraphqlRead gh query variables = do
    answer <- request gh "POST" "graphql" (Just (encode (object ["query" .= query, "variables" .= variables])))
    pure (answer >>= \(GraphqlAnswer result) -> result)

-- | Whether a path of the API answers: 'Right False' for a 404.
ghExists :: forall m. (Monad m, HasGithubRead m) => GitHub -> Text -> m (Either GhError Bool)
ghExists gh path = do
    answer <- ghGet gh path :: m (Either GhError Value)
    pure $ case answer of
      Right _ -> Right True
      Left GhNotFound -> Right False
      Left err -> Left err

class HasGithubWrite m where
  ghPost :: (ToJSON b, FromJSON a) => GitHub -> Text -> b -> m (Either GhError a)
  ghPatch :: (ToJSON b, FromJSON a) => GitHub -> Text -> b -> m (Either GhError a)
  ghGraphqlWrite :: FromJSON a => GitHub -> Text -> Value -> m (Either GhError a)

instance HasGithubWrite IO where
  -- | POST a JSON body to a REST path and read the JSON answer.
  ghPost gh path body = request gh "POST" path (Just (encode body))

  -- | PATCH a REST path with a JSON body and read the JSON answer.
  ghPatch gh path body = request gh "PATCH" path (Just (encode body))

  -- | A GraphQL query or mutation. The answer is the @data@ member; an
  -- answer with @errors@ is a failure.
  ghGraphqlWrite gh query variables = do
    answer <- request gh "POST" "graphql" (Just (encode (object ["query" .= query, "variables" .= variables])))
    pure (answer >>= \(GraphqlAnswer result) -> result)

newtype GraphqlAnswer a = GraphqlAnswer (Either GhError a)

instance FromJSON a => FromJSON (GraphqlAnswer a) where
  parseJSON = withObject "GraphQL answer" $ \o -> do
    errors <- o .:? "errors" :: Parser (Maybe [Value])
    case errors of
      Just (_ : _) -> pure (GraphqlAnswer (Left (GhFailed ("GraphQL: " <> T.take 300 (TE.decodeUtf8Lenient (BL.toStrict (encode errors)))))))
      _ -> GraphqlAnswer . Right <$> o .: "data"

-- Records ----------------------------------------------------------------

-- | A bot account: a GitHub App's login ends in @[bot]@.
isBotLogin :: Text -> Bool
isBotLogin login = "[bot]" `T.isSuffixOf` T.toLower login

loginOf :: Value -> Parser Text
loginOf = withObject "user" (.: "login")

logins :: [Value] -> Parser [Text]
logins = mapM loginOf

data Issue = Issue
  { issueNumber :: Int
  , issueTitle :: Text
  , issueBody :: Text
  , issueOpen :: Bool
  , issueAuthor :: Text
  , issueLabels :: [Text]
  , issueAssignees :: [Text]
  , issueIsPull :: Bool
  , issueCreatedAt :: UTCTime
  , issueUpdatedAt :: UTCTime
  , issueClosedAt :: Maybe UTCTime
  , issueUrl :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON Issue where
  parseJSON = withObject "issue" $ \o -> do
    number <- o .: "number"
    title <- o .: "title"
    body <- o .:? "body" .!= ""
    state <- o .: "state"
    author <- o .: "user" >>= loginOf
    labels <- o .:? "labels" .!= [] >>= mapM (withObject "label" (.: "name"))
    assignees <- o .:? "assignees" .!= [] >>= logins
    pullRequest <- o .:? "pull_request" :: Parser (Maybe Value)
    createdAt <- o .: "created_at"
    updatedAt <- o .: "updated_at"
    closedAt <- o .:? "closed_at"
    url <- o .: "html_url"
    pure
      Issue
        { issueNumber = number
        , issueTitle = title
        , issueBody = body
        , issueOpen = state == ("open" :: Text)
        , issueAuthor = author
        , issueLabels = labels
        , issueAssignees = assignees
        , issueIsPull = isJust pullRequest
        , issueCreatedAt = createdAt
        , issueUpdatedAt = updatedAt
        , issueClosedAt = closedAt
        , issueUrl = url
        }

data Comment = Comment
  { commentId :: Int
  , commentAuthor :: Text
  , commentBody :: Text
  , commentCreatedAt :: UTCTime
  , commentUpdatedAt :: UTCTime
  , commentUrl :: Text
  , commentNodeId :: Text
  -- ^ GraphQL's id of the comment, which reads its earlier revisions.
  }
  deriving stock (Eq, Show)

instance FromJSON Comment where
  parseJSON = withObject "comment" $ \o -> do
    ident <- o .: "id"
    author <- o .: "user" >>= loginOf
    body <- o .:? "body" .!= ""
    createdAt <- o .: "created_at"
    updatedAt <- o .: "updated_at"
    url <- o .: "html_url"
    nodeId <- o .:? "node_id" .!= ""
    pure
      Comment
        { commentId = ident
        , commentAuthor = author
        , commentBody = body
        , commentCreatedAt = createdAt
        , commentUpdatedAt = updatedAt
        , commentUrl = url
        , commentNodeId = nodeId
        }

data PullState = PullOpen | PullClosed | PullMerged
  deriving stock (Eq, Ord, Show, Enum, Bounded)

data Pull = Pull
  { pullNumber :: Int
  , pullTitle :: Text
  , pullBody :: Text
  , pullState :: PullState
  , pullAuthor :: Text
  , pullLabels :: [Text]
  , pullAssignees :: [Text]
  , pullCreatedAt :: UTCTime
  , pullMergedAt :: Maybe UTCTime
  , pullClosedAt :: Maybe UTCTime
  , pullMergeCommit :: Maybe Text
  , pullHeadSha :: Text
  , pullBaseRef :: Text
  , pullUrl :: Text
  }
  deriving stock (Eq, Show)

instance FromJSON Pull where
  parseJSON = withObject "pull request" $ \o -> do
    number <- o .: "number"
    title <- o .: "title"
    body <- o .:? "body" .!= ""
    state <- o .: "state" :: Parser Text
    author <- o .: "user" >>= loginOf
    labels <- o .:? "labels" .!= [] >>= mapM (withObject "label" (.: "name"))
    assignees <- o .:? "assignees" .!= [] >>= logins
    createdAt <- o .: "created_at"
    mergedAt <- o .:? "merged_at"
    closedAt <- o .:? "closed_at"
    mergeCommit <- o .:? "merge_commit_sha"
    headSha <- o .: "head" >>= (.: "sha")
    baseRef <- o .: "base" >>= (.: "ref")
    url <- o .: "html_url"
    pure
      Pull
        { pullNumber = number
        , pullTitle = title
        , pullBody = body
        , pullState = if isJust mergedAt then PullMerged else if state == "open" then PullOpen else PullClosed
        , pullAuthor = author
        , pullLabels = labels
        , pullAssignees = assignees
        , pullCreatedAt = createdAt
        , pullMergedAt = mergedAt
        , pullClosedAt = closedAt
        , pullMergeCommit = mergeCommit
        , pullHeadSha = headSha
        , pullBaseRef = baseRef
        , pullUrl = url
        }

-- | An issue of a repository (@owner/name@) by its number.
getIssue :: forall m. HasGithubRead m => GitHub -> Text -> Int -> m (Either GhError Issue)
getIssue gh repo number = ghGet gh ("repos/" <> repo <> "/issues/" <> T.pack (show number))

-- | All comments of an issue, oldest first; at most 1,000.
getComments :: forall m. HasGithubRead m => GitHub -> Text -> Int -> m (Either GhError [Comment])
getComments gh repo number = ghGetAll gh 10 ("repos/" <> repo <> "/issues/" <> T.pack (show number) <> "/comments")

-- | A pull request of a repository (@owner/name@) by its number.
getPull :: forall m. HasGithubRead m => GitHub -> Text -> Int -> m (Either GhError Pull)
getPull gh repo number = ghGet gh ("repos/" <> repo <> "/pulls/" <> T.pack (show number))

instance (Monad m, HasGithubRead m) => HasGithubRead (WriterT [Text] m) where
  ghGet         gh        = lift . ghGet gh
  ghGetAll      gh n      = lift . ghGetAll gh n
  ghRaw         gh r ref p = lift . ghRaw gh r ref $ p
  ghGraphqlRead gh q v    = lift . ghGraphqlRead gh q $ v


instance (Monad m, HasGithubWrite m) => HasGithubWrite (WriterT [Text] m) where
  ghPost         gh p b = lift . ghPost gh p $ b
  ghPatch        gh p b = lift . ghPatch gh p $ b
  ghGraphqlWrite gh q v = lift . ghGraphqlWrite gh q $ v
