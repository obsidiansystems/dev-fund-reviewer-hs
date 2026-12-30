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
  , failRead
  , logUnread

    -- * Requests
  , ghGet
  , ghGetAll
  , ghGetUntil
  , ghPost
  , ghPatch
  , ghGraphql
  , ghRaw
  , ghExists
  , comparisonPath
  , comparisonStatusPath
  , ComparisonStatus (..)
  , TreeAnswer (..)
  , getTree
  , graphqlWaits
  , readWaits
  , retryStatuses
  , statusIn
  , retrying
  , logResent
  , readAnswer
  , GraphqlAnswer (..)

    -- * Issues, comments and pull requests
  , Issue (..)
  , Comment (..)
  , PullState (..)
  , Pull (..)
  , issuePath
  , getIssue
  , issueCommentPath
  , getComment
  , getComments
  , pullPath
  , getPull
  , isBotLogin
  ) where

import Control.Applicative (optional)
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, SomeException, fromException, throwIO, try)
import Control.Monad (when)
import Data.Aeson (FromJSON (..), ToJSON, Value, decode', eitherDecode', encode, genericParseJSON, object, withObject, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Dfreview.Json (enumOptions)
import Dfreview.Regex (Regex, capture, regex)
import Dfreview.Text (failureLine, firstLine, plural)
import GHC.Generics (Generic)
import Network.HTTP.Client qualified as Client
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types (Method, statusCode)
import System.Environment (lookupEnv)
import System.IO (stderr)

data GitHub = GitHub
  { gitHubManager :: Client.Manager
  , gitHubToken :: Maybe Text
  }

mkGitHub :: Maybe Text -> IO GitHub
mkGitHub token = do
  manager <- newTlsManager
  pure GitHub{gitHubManager = manager, gitHubToken = token}

-- | A client with the token of @GITHUB_TOKEN@ or @GH_TOKEN@, if either is set.
newGitHub :: IO GitHub
newGitHub = do
  values <- mapM lookupEnv ["GITHUB_TOKEN", "GH_TOKEN"]
  mkGitHub $ T.pack <$> listToMaybe [v | Just v <- values, not (null v)]

-- | A client that sends this token with every request.
gitHubWithToken :: Text -> IO GitHub
gitHubWithToken = mkGitHub . Just

data GhError
  = -- | 404 or 410. GitHub also answers this way for a private repository.
    GhNotFound
  | -- | Any other answer that is not a success, with GitHub's words for the
    -- error: empty when the answer has none, as the page of a gateway, and
    -- for a raw file, whose answer is not read.
    GhStatus Int Text
  | -- | The request could not be made or its answer not read.
    GhFailed Text
  deriving stock (Eq, Show)

-- | The error in words, for a check's detail or a job's log.
describeError :: GhError -> Text
describeError = \case
  GhNotFound -> "GitHub does not have it, or does not show it to the bot"
  GhStatus code "" -> answered code
  GhStatus code why -> answered code <> ": " <> why
  GhFailed why -> "the read from GitHub failed: " <> why

-- | The status of an answer, in words.
answered :: Int -> Text
answered code = "GitHub answered " <> T.pack (show code)

-- | Stop at a failed read, with an error that says what could not be read
-- from GitHub, and why.
failRead :: Text -> GhError -> IO a
failRead what err = fail (T.unpack (what <> " could not be read: " <> describeError err))

-- | Say in the job's log what could not be read from GitHub, what follows
-- from that, and why it could not be read.
logUnread :: Text -> Text -> GhError -> IO ()
logUnread what consequence err =
  logLine (TE.encodeUtf8 ("dfreview: " <> what <> " could not be read, so " <> consequence <> ": " <> firstLine (describeError err)))

-- | Write a line to the job's log in one write, so that the lines of two
-- reads that run at once do not mix.
logLine :: BS.ByteString -> IO ()
logLine line = BS.hPutStr stderr (line <> "\n")

ghException :: SomeException -> GhError
ghException = GhFailed . failureLine

-- | The seconds to wait before each of the four new tries of a read or an
-- edit.
readWaits :: [Int]
readWaits = [2, 4, 8, 16]

-- | The waits of a GraphQL text: a query is a read, and any other text,
-- such as a mutation, is sent once. A query starts with @query@, or in its
-- shorthand form with @{@, after any white space.
graphqlWaits :: Text -> [Int]
graphqlWaits query = if "query" `T.isPrefixOf` start || "{" `T.isPrefixOf` start then readWaits else []
  where
    start = T.stripStart query

-- | The statuses after which a read or an edit of GitHub is sent again: the
-- answers of a gateway or a server that could not serve it at that moment.
-- Any other answer, 500 and 429 included, is the request's.
retryStatuses :: [Int]
retryStatuses = [502, 503, 504]

-- | The status of an answer when it is one of the given ones, after which
-- 'retrying' sends a request again.
statusIn :: [Int] -> Int -> Maybe Int
statusIn statuses code = find (== code) statuses

-- | Send a request, and send it again after each of the waits, in seconds,
-- while it fails in a way that may pass: the function gives the status of
-- such an answer, and 'Nothing' for any other, or its connection failed
-- ('connectionFailure'). Each time it reports why, before it waits. The
-- last try's answer or failure is the request's.
retrying :: (Text -> IO ()) -> [Int] -> (answer -> Maybe Int) -> IO answer -> IO answer
retrying report waits mayPass send = case waits of
  [] -> send
  seconds : later -> do
    outcome <- try send
    case either connectionFailure (fmap answered . mayPass) outcome of
      Nothing -> either throwIO pure outcome
      Just why -> do
        report (why <> "; sent again in " <> plural seconds "second")
        threadDelay (seconds * 1_000_000)
        retrying report later mayPass send

-- | The words for a connection that was not made, or broke before the
-- whole answer came: the HTTP client's, or the socket's own when it failed
-- while the answer's body was read, which the client passes on as it is.
-- TLS that fails at that point gives none, since telling it apart needs the
-- @tls@ package. Nor does a failure of another kind, such as an address the
-- client cannot read or no support for TLS, or a response timeout: as with
-- the model's API, a request whose answer did not come in time is not sent
-- again.
connectionFailure :: SomeException -> Maybe Text
connectionFailure failure
  | Just (Client.HttpExceptionRequest _ why) <- fromException failure, broken why = reason
  | Just (_ :: IOException) <- fromException failure = reason
  | otherwise = Nothing
  where
    reason = Just (failureLine failure)
    broken = \case
      Client.ConnectionTimeout -> True
      Client.ConnectionFailure _ -> True
      -- the socket or TLS failed; over TLS, also a host that was not reached
      Client.InternalException _ -> True
      Client.ConnectionClosed -> True
      Client.NoResponseDataReceived -> True
      Client.IncompleteHeaders -> True
      Client.ResponseBodyTooShort _ _ -> True
      -- also when the connection closes inside a chunk of the answer
      Client.InvalidChunkHeaders -> True
      _ -> False

-- | Say in the job's log that a request is sent again: its method, host
-- and path, and why.
logResent :: Client.Request -> Text -> IO ()
logResent req why = logLine (Client.method req <> " " <> Client.host req <> Client.path req <> ": " <> TE.encodeUtf8 why)

-- | Send a request with the client's manager, and send it again after each
-- of the waits as 'retrying' says, with a line in the job's log each time.
httpRetrying :: GitHub -> [Int] -> Client.Request -> IO (Client.Response BL.ByteString)
httpRetrying gh waits req = retrying (logResent req) waits mayPass (Client.httpLbs req (gitHubManager gh))
  where
    mayPass = statusIn retryStatuses . statusCode . Client.responseStatus

-- | One request to @https://api.github.com/<path>@, sent again after each
-- of the waits as 'retrying' says. A POST is given none: GitHub may have
-- carried out a try whose answer failed.
request :: FromJSON a => GitHub -> [Int] -> Method -> Text -> Maybe BL.ByteString -> IO (Either GhError a)
request gh waits method path body = (>>= answerValue) <$> answerTo gh waits method path body

-- | The answer to such a request, whatever its status.
answerTo :: GitHub -> [Int] -> Method -> Text -> Maybe BL.ByteString -> IO (Either GhError (Client.Response BL.ByteString))
answerTo gh waits method path body =
  fmap (either (Left . ghException) Right) . try $ do
    initial <- Client.parseRequest ("https://api.github.com/" <> T.unpack (T.dropWhile (== '/') path))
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
    httpRetrying gh waits req

-- | The value that an answer gives, or its error.
answerValue :: FromJSON a => Client.Response BL.ByteString -> Either GhError a
answerValue response = readAnswer (statusCode (Client.responseStatus response)) (Client.responseBody response)

-- | What an answer with this status and body gives: its value, or the error.
readAnswer :: FromJSON a => Int -> BL.ByteString -> Either GhError a
readAnswer code bytes
  | code == 404 || code == 410 = Left GhNotFound
  | code < 200 || code >= 300 = Left (GhStatus code (maybe "" (T.take 200 . errorWords) (decode' bytes)))
  | otherwise = either (Left . GhFailed . T.pack) Right (eitherDecode' (if BL.null bytes then "null" else bytes))

-- | GitHub's words for an error: its type, which only GraphQL gives, its
-- message, and the messages of the errors it holds, which say why a write
-- was refused. An error it holds without a message is left out. A message
-- is given without the full stop at its end, since the sentence that
-- quotes it has its own. The type stands first, so that no cut takes it.
newtype ErrorWords = ErrorWords {errorWords :: Text}

instance FromJSON ErrorWords where
  parseJSON = withObject "GitHub's error" $ \o -> do
    kind <- o .:? "type"
    message <- T.dropWhileEnd (== '.') <$> o .: "message"
    below <- optional (o .: "errors")
    let reasons = mapMaybe (parseMaybe parseJSON) (fromMaybe [] below)
    pure (ErrorWords (T.intercalate ": " (maybeToList kind <> [message] <> map errorWords reasons)))

-- | @ghGet gh "repos/owner/name/issues/7"@
ghGet :: FromJSON a => GitHub -> Text -> IO (Either GhError a)
ghGet gh path = request gh readWaits "GET" path Nothing

-- | Every page of a list, 100 entries a page, up to a number of pages. A
-- list that is longer than that is an error, never a partial answer: a
-- check must not pass for the part of a list the bot did not read.
ghGetAll :: FromJSON a => GitHub -> Int -> Text -> IO (Either GhError [a])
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

-- | What GitHub gives in pages, each with the address of the next one, such
-- as its record of pushes or a commit's check runs: the pages together, from
-- the first to the one on which the function finds what the caller needs, or
-- to the last, and at most this many of them.
ghGetUntil :: (FromJSON a, Monoid a) => GitHub -> Int -> (a -> Bool) -> Text -> IO (Either GhError a)
ghGetUntil gh maxPages enough = go 1 mempty
  where
    go page acc path = do
      answer <- answerTo gh readWaits "GET" path Nothing
      case answer >>= \response -> (,nextPage response) <$> answerValue response of
        Left err -> pure (Left err)
        Right (entries, Just next) | page < maxPages, not (enough entries) -> go (page + 1) (acc <> entries) next
        Right (entries, _) -> pure (Right (acc <> entries))

-- | The path of the page after the one that an answer gives, from the
-- answer's @Link@ header.
nextPage :: Client.Response body -> Maybe Text
nextPage response = capture nextLink . TE.decodeUtf8Lenient =<< lookup "Link" (Client.responseHeaders response)

-- | @<https:\/\/api.github.com\/repositories\/7\/activity?after=Y3Vy>; rel="next"@
nextLink :: Regex
nextLink = regex "<https://api\\.github\\.com/([^<>]*)>; rel=\"next\""

-- | POST a JSON body to a REST path and read the JSON answer.
ghPost :: (ToJSON b, FromJSON a) => GitHub -> Text -> b -> IO (Either GhError a)
ghPost gh path body = request gh [] "POST" path (Just (encode body))

-- | PATCH a REST path with a JSON body and read the JSON answer. It is sent
-- again as a read is, since the same edit made twice changes nothing.
ghPatch :: (ToJSON b, FromJSON a) => GitHub -> Text -> b -> IO (Either GhError a)
ghPatch gh path body = request gh readWaits "PATCH" path (Just (encode body))

-- | A GraphQL query or mutation. The answer is the @data@ member; an
-- answer with @errors@ is a failure.
ghGraphql :: FromJSON a => GitHub -> Text -> Value -> IO (Either GhError a)
ghGraphql gh query variables =
  (>>= graphqlAnswer) <$> request gh (graphqlWaits query) "POST" "graphql" (Just (encode (object ["query" .= query, "variables" .= variables])))

-- | The @data@ of a GraphQL answer, or a failure when it has @errors@.
newtype GraphqlAnswer a = GraphqlAnswer {graphqlAnswer :: Either GhError a}

instance FromJSON a => FromJSON (GraphqlAnswer a) where
  parseJSON = withObject "GraphQL answer" $ \o -> do
    errors <- o .:? "errors" .!= []
    case errors of
      [] -> GraphqlAnswer . Right <$> o .: "data"
      _ -> pure (GraphqlAnswer (Left (GhFailed ("GraphQL: " <> T.take 300 (T.intercalate "; " (map errorWords errors))))))

-- | A file of a repository at a commit, branch or tag, as text.
ghRaw :: GitHub -> Text -> Text -> FilePath -> IO (Either GhError Text)
ghRaw gh repo ref path = do
  outcome <- try $ do
    req <- Client.parseRequest (T.unpack ("https://raw.githubusercontent.com/" <> repo <> "/" <> ref <> "/" <> T.pack path))
    httpRetrying gh readWaits req{Client.requestHeaders = [("User-Agent", "dev-fund-reviewer")]}
  pure $ case outcome of
    Left err -> Left (ghException err)
    Right response -> case statusCode (Client.responseStatus response) of
      200 -> Right (TE.decodeUtf8Lenient (BL.toStrict (Client.responseBody response)))
      404 -> Left GhNotFound
      code -> Left (GhStatus code "")

-- | Whether a path of the API answers: 'Right False' for a 404.
ghExists :: GitHub -> Text -> IO (Either GhError Bool)
ghExists gh path = do
  answer <- ghGet gh path :: IO (Either GhError Value)
  pure $ case answer of
    Right _ -> Right True
    Left GhNotFound -> Right False
    Left err -> Left err

-- | The path of GitHub's comparison of two versions of a repository, which
-- are given as in the address of its page: @v1.0.0...v1.1.0@.
comparisonPath :: Text -> Text -> Text
comparisonPath repo versions = "repos/" <> repo <> "/compare/" <> versions

-- | The path of GitHub's comparison of two commits or branches, which says
-- how the second stands to the first. A branch is given by its name with
-- the escapes of an address. The second page of a comparison one commit a
-- page long has no list of files, so the answer stays small.
comparisonStatusPath :: Text -> Text -> Text -> Text
comparisonStatusPath repo first second = comparisonPath repo (first <> "..." <> second) <> "?per_page=1&page=2"

-- | How the second of two commits stands to the first, in the words of
-- @status@ in GitHub's comparison of them.
data ComparisonStatus = Ahead | Behind | Identical | Diverged
  deriving stock (Eq, Show, Generic)

instance FromJSON ComparisonStatus where parseJSON = genericParseJSON (enumOptions "" '-')

-- | GitHub's list of the paths of a tree, with its folders, its submodules
-- and its symbolic links. One that it cut short is an error, never a partial
-- list.
newtype TreeAnswer = TreeAnswer [FilePath]
  deriving stock (Eq, Show)

instance FromJSON TreeAnswer where
  parseJSON = withObject "tree" $ \o -> do
    cutShort <- o .: "truncated"
    when cutShort (fail "GitHub cut the list short")
    TreeAnswer <$> (mapM (withObject "entry" (.: "path")) =<< o .: "tree")

-- | The paths of a repository at a commit.
getTree :: GitHub -> Text -> Text -> IO (Either GhError TreeAnswer)
getTree gh repo sha = ghGet gh ("repos/" <> repo <> "/git/trees/" <> sha <> "?recursive=1")

-- Records ----------------------------------------------------------------

-- | A bot account: a GitHub App's login ends in @[bot]@.
isBotLogin :: Text -> Bool
isBotLogin login = "[bot]" `T.isSuffixOf` T.toLower login

loginOf :: Value -> Parser Text
loginOf = withObject "user" (.: "login")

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
    assignees <- o .:? "assignees" .!= [] >>= mapM loginOf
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
  , pullChangedFiles :: Int
  -- ^ How many files it changes; 0 in an answer that does not say.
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
    assignees <- o .:? "assignees" .!= [] >>= mapM loginOf
    createdAt <- o .: "created_at"
    mergedAt <- o .:? "merged_at"
    closedAt <- o .:? "closed_at"
    mergeCommit <- o .:? "merge_commit_sha"
    headSha <- o .: "head" >>= (.: "sha")
    baseRef <- o .: "base" >>= (.: "ref")
    url <- o .: "html_url"
    changedFiles <- o .:? "changed_files" .!= 0
    pure
      Pull
        { pullNumber = number
        , pullTitle = title
        , pullBody = body
        , pullState = case (isJust mergedAt, state) of
            (True, _) -> PullMerged
            (_, "open") -> PullOpen
            _ -> PullClosed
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
        , pullChangedFiles = changedFiles
        }

-- | The API's path of an issue, by its number. GitHub's list of issues holds
-- the pull requests too.
issuePath :: Text -> Int -> Text
issuePath repo number = "repos/" <> repo <> "/issues/" <> T.pack (show number)

-- | An issue of a repository (@owner/name@) by its number.
getIssue :: GitHub -> Text -> Int -> IO (Either GhError Issue)
getIssue gh repo number = ghGet gh (issuePath repo number)

-- | The API's path of a comment on an issue or a pull request, by its id.
issueCommentPath :: Text -> Int -> Text
issueCommentPath repo ident = "repos/" <> repo <> "/issues/comments/" <> T.pack (show ident)

-- | One comment on an issue or a pull request by its id.
getComment :: GitHub -> Text -> Int -> IO (Either GhError Comment)
getComment gh repo ident = ghGet gh (issueCommentPath repo ident)

-- | All comments of an issue, oldest first; at most 1,000.
getComments :: GitHub -> Text -> Int -> IO (Either GhError [Comment])
getComments gh repo number = ghGetAll gh 10 (issuePath repo number <> "/comments")

-- | The API's path of a pull request, by its number.
pullPath :: Text -> Int -> Text
pullPath repo number = "repos/" <> repo <> "/pulls/" <> T.pack (show number)

-- | A pull request of a repository (@owner/name@) by its number.
getPull :: GitHub -> Text -> Int -> IO (Either GhError Pull)
getPull gh repo number = ghGet gh (pullPath repo number)
