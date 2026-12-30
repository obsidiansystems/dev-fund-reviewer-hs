-- | A GitHub in memory. Its client sends every request to a function of the
-- test in place of the network, so a function that reads or writes GitHub
-- runs in a test as it does against the real one.
module Dfreview.StandIn
  ( Call (..)
  , Answers
  , answering
  , recordedAnswer
  , answeringAfter
  , answeringPages
  , pagesFrom
  , unreadable
  , errorStarting
  , asking
  , webReader
  , literalAddress
  , recorded
  , issueAnswers
  , pullAnswers
  , withList
  , withReviewers
  , milestoneIssue
  , proposalPull
  , issueComment
  , stateComment
  , issueAddress
  , pullAddress
  , issuesPath
  , commentAddress
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException)
import Data.Aeson (Value (..), decodeStrict', eitherDecode, eitherDecodeFileStrict', encode, object, toJSON, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Dfreview.GitHub (GitHub (..))
import Dfreview.Http (Http (..))
import Dfreview.State (withState)
import Dfreview.Text (showText)
import Dfreview.Types.State (BotState (..))
import Network.HTTP.Client (Manager, defaultManagerSettings, managerSetProxy, newManager, noProxy)
import Network.HTTP.Client.Internal (Connection, ManagerSettings (..), makeConnection)
import Network.Socket (AddrInfo (..), AddrInfoFlag (..), SockAddr, defaultHints, getAddrInfo)
import System.IO.Error (ioeGetErrorString)

-- | One request a test's GitHub was sent.
data Call = Call
  { callMethod :: Text
  , callPath :: Text
  -- ^ The path with its query, after the host.
  , callBody :: Value
  -- ^ The JSON body, or 'Null' when there is none.
  , callToken :: Maybe Text
  -- ^ The token it was sent with, when there is one.
  }
  deriving stock (Eq, Show)

-- | What a test's GitHub answers to each request: the status, and the JSON
-- of the answer's body, or a 'String' with a file's text, which for a
-- redirect is the address it leads to.
type Answers = Call -> (Int, Value)

-- | A client that answers each request with the status and the JSON the
-- function gives for it, and the requests it was sent so far, in order.
answering :: Answers -> IO (GitHub, IO [Call])
answering answer = answeringAfter (const answer)

-- | As 'answering', for an answer that an earlier request changes: the
-- function is also given the requests before this one, in order.
answeringAfter :: ([Call] -> Answers) -> IO (GitHub, IO [Call])
answeringAfter answer = replying (\earlier -> reply "" . answer earlier)

-- | As 'answering', for a list that GitHub pages by a cursor: the function
-- gives a page, and the path of the next one for the answer's @Link@ header.
answeringPages :: (Call -> (Value, Maybe Text)) -> IO (GitHub, IO [Call])
answeringPages page = replying $ \_ call ->
  let (entries, next) = page call
   in reply (foldMap linkTo next) (200, entries)
  where
    linkTo path = "Link: <https://api.github.com" <> TE.encodeUtf8 path <> ">; rel=\"next\"\r\n"

-- | These answers as the pages of a list whose first page has this path, for
-- 'answeringPages'.
pagesFrom :: Text -> [Value] -> Call -> (Value, Maybe Text)
pagesFrom first answers call = fromMaybe (Null, Nothing) (lookup (callPath call) pages)
  where
    pages = zip paths (zip answers (map Just (drop 1 paths) <> [Nothing]))
    paths = take (length answers) (first : [first <> "&page=" <> showText page | page <- [2 :: Int ..]])

-- | A client that answers each request with the bytes the function gives for
-- the requests before it and the request.
replying :: ([Call] -> Call -> ByteString) -> IO (GitHub, IO [Call])
replying answer = do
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
                earlier <- reverse <$> readIORef calls
                modifyIORef' calls (call :)
                pure (answer earlier call)
      makeConnection receive (\bytes -> modifyIORef' written (<> bytes)) (pure ()) :: IO Connection

-- | What an action gives when GitHub answers so, and the paths it asked
-- for, in order.
asking :: Answers -> (GitHub -> IO a) -> IO (a, [Text])
asking answer act = do
  (gh, calls) <- answering answer
  result <- act gh
  paths <- map callPath <$> calls
  pure (result, paths)

-- | The web reader on a GitHub in memory, which answers its reads too. The
-- build that runs the tests has no network to look a host up in, so every
-- host name stands for one public address. A literal address stands for
-- itself, so that one that is not public is refused here as well.
webReader :: GitHub -> Http
webReader gh = Http{httpManager = gitHubManager gh, httpAddresses = addresses, httpMaxBytes = 100_000, httpSeconds = 10}
  where
    addresses host = literalAddress host <|> literalAddress "93.184.216.34"

-- | The address that a text such as @127.0.0.1@ or @::1@ gives, with no
-- lookup. It fails for a host name.
literalAddress :: Text -> IO [SockAddr]
literalAddress text = map addrAddress <$> getAddrInfo (Just defaultHints{addrFlags = [AI_NUMERICHOST]}) (Just (T.unpack text)) Nothing

-- | An answer recorded as JSON text.
recorded :: BL.ByteString -> Value
recorded = either error id . eitherDecode

-- | The JSON that GitHub or a command answered, from the file of this name in
-- @test\/fixtures@.
recordedAnswer :: FilePath -> IO Value
recordedAnswer name = eitherDecodeFileStrict' ("test/fixtures/" <> name <> ".json") >>= either fail pure

-- | The request that stands in the bytes a client wrote.
callOf :: ByteString -> Call
callOf bytes = case BC.words (BC.takeWhile (/= '\r') bytes) of
  method : path : _ ->
    Call
      { callMethod = TE.decodeUtf8Lenient method
      , callPath = TE.decodeUtf8Lenient path
      , callBody = fromMaybe Null (decodeStrict' body)
      , callToken = token
      }
  _ -> error ("not a request: " <> T.unpack (TE.decodeUtf8Lenient bytes))
  where
    (headers, rest) = BS.breakSubstring "\r\n\r\n" bytes
    body = BS.drop 4 rest
    token = listToMaybe (mapMaybe (T.stripPrefix "Authorization: Bearer ") (T.splitOn "\r\n" (TE.decodeUtf8Lenient headers)))

-- | An answer as it stands on the wire, with these header lines too. A text
-- alone is a file's or, for a redirect, the address it leads to, since no
-- answer of GitHub's API is one.
reply :: ByteString -> (Int, Value) -> ByteString
reply headers (status, value) =
  "HTTP/1.1 " <> BC.pack (show status) <> " Answer\r\nConnection: close\r\n" <> headers <> location <> "Content-Length: " <> BC.pack (show (BS.length body)) <> "\r\n\r\n" <> body
  where
    body = case value of
      String text -> TE.encodeUtf8 text
      _ -> BL.toStrict (encode value)
    location = case value of
      String address | status >= 300, status < 400 -> "Location: " <> TE.encodeUtf8 address <> "\r\n"
      _ -> ""

-- | A GitHub that answers every request with an error.
unreadable :: IO GitHub
unreadable = fst <$> answering (const (500, Null))

-- | Whether the message of an error starts with these words, for an example
-- of a function that stops at a failed read.
errorStarting :: String -> IOException -> Bool
errorStarting start problem = start `isPrefixOf` ioeGetErrorString problem

-- | What GitHub answers about an open milestone issue with this body: the
-- issue, these comments, a hundred on the first page of their list and the
-- others on the second, and a 404 to every other request.
issueAnswers :: UTCTime -> Int -> Text -> [Value] -> Answers
issueAnswers time number body comments call = case T.stripPrefix (issuesPath <> T.pack (show number)) (callPath call) of
  Just "" -> (200, milestoneIssue time number body)
  Just "/comments?per_page=100&page=1" -> (200, toJSON (take 100 comments))
  Just "/comments?per_page=100&page=2" -> (200, toJSON (drop 100 comments))
  _ -> (404, Null)

-- | What GitHub answers about an open pull request of the Fund's repository
-- with these labels and these assignees, and a 404 to every other request.
pullAnswers :: Int -> [Text] -> [Text] -> Answers
pullAnswers number labels assignees call
  | callPath call == "/repos/canton-foundation/canton-dev-fund/pulls/" <> T.pack (show number) = (200, pull)
  | otherwise = (404, Null)
  where
    pull =
      proposalPull
        number
        [ "labels" .= [object ["name" .= label] | label <- labels]
        , "assignees" .= [object ["login" .= login] | login <- assignees]
        ]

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

-- | An open pull request of the Fund's repository by alice-dev, titled
-- Proposal, as GitHub's REST API gives it, cut to the fields the bot needs.
-- The given fields are added to these, or take their place.
proposalPull :: Int -> [Pair] -> Value
proposalPull number given =
  object $
    [ "number" .= number
    , "title" .= ("Proposal" :: Text)
    , "state" .= ("open" :: Text)
    , "user" .= object ["login" .= ("alice-dev" :: Text)]
    , "created_at" .= ("2026-10-28T00:00:00Z" :: Text)
    , "head" .= object ["sha" .= ("abc123" :: Text)]
    , "base" .= object ["ref" .= ("main" :: Text)]
    , "html_url" .= pullAddress number
    ]
      <> given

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
    , "html_url" .= commentAddress issue ident
    ]

-- | The bot's own comment with this id, whose second line holds this state,
-- on the issue the state is of.
stateComment :: UTCTime -> Int -> BotState -> Value
stateComment time ident state =
  issueComment time (stateIssue state) ident "dev-fund-reviewer[bot]" (withState state "**Status:** Review posted.")

-- | The address of an issue of the Fund's repository.
issueAddress :: Int -> Text
issueAddress number = "https://github.com/canton-foundation/canton-dev-fund/issues/" <> T.pack (show number)

-- | The address of a pull request of the Fund's repository.
pullAddress :: Int -> Text
pullAddress number = "https://github.com/canton-foundation/canton-dev-fund/pull/" <> T.pack (show number)

-- | The address of a comment, by its id, on an issue of the Fund's
-- repository.
commentAddress :: Int -> Int -> Text
commentAddress issue ident = issueAddress issue <> "#issuecomment-" <> T.pack (show ident)

-- | The path of the Fund's issues, as a client asks GitHub for them.
issuesPath :: Text
issuesPath = "/repos/canton-foundation/canton-dev-fund/issues/"
