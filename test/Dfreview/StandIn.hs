-- | A GitHub in memory. Its client sends every request to a function of the
-- test in place of the network, so a function that reads or writes GitHub
-- runs in a test as it does against the real one.
module Dfreview.StandIn
  ( Call (..)
  , Answers
  , answering
  , issueAnswers
  , withList
  , withReviewers
  , milestoneIssue
  , issueComment
  , stateComment
  ) where

import Data.Aeson (Value (..), decodeStrict', encode, object, toJSON, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Dfreview.GitHub (GitHub (..))
import Dfreview.State (withState)
import Dfreview.Types.State (BotState (..))
import Network.HTTP.Client (Manager, defaultManagerSettings, managerSetProxy, newManager, noProxy)
import Network.HTTP.Client.Internal (Connection, ManagerSettings (..), makeConnection)

-- | One request a test's GitHub was sent.
data Call = Call
  { callMethod :: Text
  , callPath :: Text
  -- ^ The path with its query, after the host.
  , callBody :: Value
  -- ^ The JSON body, or 'Null' when there is none.
  }
  deriving stock (Eq, Show)

-- | What a test's GitHub answers to each request: the status, and the JSON
-- of the answer's body.
type Answers = Call -> (Int, Value)

-- | A client that answers each request with the status and the JSON the
-- function gives for it, and the requests it was sent so far, in order.
answering :: Answers -> IO (GitHub, IO [Call])
answering answer = do
  calls <- newIORef []
  let inMemory = pure (\_ _ _ -> connection calls)
  -- every request in memory, with TLS or without, and no proxy, which the
  -- client would otherwise take from the environment
  manager <- newManager (managerSetProxy noProxy defaultManagerSettings{managerRawConnection = inMemory, managerTlsConnection = inMemory}) :: IO Manager
  pure (GitHub{gitHubManager = manager, gitHubToken = Nothing}, reverse <$> readIORef calls)
  where
    -- one connection serves one request: what the client wrote before it first reads
    connection calls = do
      written <- newIORef BS.empty
      unread <- newIORef True
      let receive = do
            first <- atomicModifyIORef' unread (False,)
            if not first
              then pure BS.empty
              else do
                call <- callOf <$> readIORef written
                modifyIORef' calls (call :)
                pure (reply (answer call))
      makeConnection receive (\bytes -> modifyIORef' written (<> bytes)) (pure ()) :: IO Connection

-- | The request that stands in the bytes a client wrote.
callOf :: ByteString -> Call
callOf bytes = case BC.words (BC.takeWhile (/= '\r') bytes) of
  method : path : _ ->
    Call
      { callMethod = TE.decodeUtf8Lenient method
      , callPath = TE.decodeUtf8Lenient path
      , callBody = fromMaybe Null (decodeStrict' body)
      }
  _ -> error ("not a request: " <> T.unpack (TE.decodeUtf8Lenient bytes))
  where
    body = BS.drop 4 (snd (BS.breakSubstring "\r\n\r\n" bytes))

-- | An answer as it stands on the wire.
reply :: (Int, Value) -> ByteString
reply (status, value) =
  "HTTP/1.1 " <> BC.pack (show status) <> " Answer\r\nConnection: close\r\nContent-Length: " <> BC.pack (show (BS.length body)) <> "\r\n\r\n" <> body
  where
    body = BL.toStrict (encode value)

-- | What GitHub answers about an open milestone issue with this body: the
-- issue, these comments, a hundred on the first page of their list and the
-- others on the second, and a 404 to every other request.
issueAnswers :: UTCTime -> Int -> Text -> [Value] -> Answers
issueAnswers time number body comments call = case T.stripPrefix ("/repos/canton-foundation/canton-dev-fund/issues/" <> T.pack (show number)) (callPath call) of
  Just "" -> (200, milestoneIssue time number body)
  Just "/comments?per_page=100&page=1" -> (200, toJSON (take 100 comments))
  Just "/comments?per_page=100&page=2" -> (200, toJSON (drop 100 comments))
  _ -> (404, Null)

-- | What GitHub answers when a read of the Fund's list of this name, such as
-- reviewers, gets this answer, and every other request the given one.
withList :: Text -> (Int, Value) -> Answers -> Answers
withList name answer others call
  | callPath call == path = answer
  | otherwise = others call
  where
    path = "/canton-foundation/canton-dev-fund/HEAD/.github/dev-fund-reviewer/" <> name <> ".yml"

-- | What GitHub answers when the Fund's repository has a reviewers.yml that
-- lists these logins: that file, and the given answer to every other
-- request.
withReviewers :: [Text] -> Answers -> Answers
withReviewers logins = withList "reviewers" (200, reviewers)
  where
    -- a list is YAML, and JSON is YAML too
    reviewers = object ["reviewers" .= object ["sig" .= [object ["login" .= login] | login <- logins]]]

-- | An open issue of the Fund's repository by grantee-one, titled
-- Milestone 2, as GitHub's REST API gives it, cut to some of the fields the
-- bot reads.
milestoneIssue :: UTCTime -> Int -> Text -> Value
milestoneIssue time number body =
  object
    [ "number" .= number
    , "title" .= ("Milestone 2" :: Text)
    , "body" .= body
    , "state" .= ("open" :: Text)
    , "user" .= object ["login" .= ("grantee-one" :: Text)]
    , "created_at" .= time
    , "updated_at" .= time
    , "html_url" .= issueAddress number
    ]

-- | A comment on an issue of the Fund's repository, as GitHub's REST API
-- gives it, cut to some of the fields the bot reads.
issueComment :: UTCTime -> Int -> Int -> Text -> Text -> Value
issueComment time issue ident author body =
  object
    [ "id" .= ident
    , "user" .= object ["login" .= author]
    , "body" .= body
    , "created_at" .= time
    , "updated_at" .= time
    , "html_url" .= (issueAddress issue <> "#issuecomment-" <> T.pack (show ident))
    ]

-- | The bot's own comment with this id, whose second line holds this state,
-- on the issue the state is of.
stateComment :: UTCTime -> Int -> BotState -> Value
stateComment time ident state =
  issueComment time (stateIssue state) ident "dev-fund-reviewer[bot]" (withState state "**Status:** Review posted.")

-- | The address of an issue of the Fund's repository.
issueAddress :: Int -> Text
issueAddress number = "https://github.com/canton-foundation/canton-dev-fund/issues/" <> T.pack (show number)
