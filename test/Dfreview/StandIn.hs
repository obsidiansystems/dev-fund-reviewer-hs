-- | A GitHub in memory. Its client sends every request to a function of the
-- test in place of the network, so a function that reads or writes GitHub
-- runs in a test as it does against the real one.
module Dfreview.StandIn (Call (..), answering, milestoneIssue, issueComment) where

import Data.Aeson (Value (..), decodeStrict', encode, object, (.=))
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

-- | A client that answers each request with the status and the JSON the
-- function gives for it, and the requests it was sent so far, in order.
answering :: (Call -> (Int, Value)) -> IO (GitHub, IO [Call])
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
  method : path : _ -> Call{callMethod = TE.decodeUtf8Lenient method, callPath = TE.decodeUtf8Lenient path, callBody = fromMaybe Null (decodeStrict' body)}
  _ -> error ("not a request: " <> T.unpack (TE.decodeUtf8Lenient bytes))
  where
    body = BS.drop 4 (snd (BS.breakSubstring "\r\n\r\n" bytes))

-- | An answer as it stands on the wire.
reply :: (Int, Value) -> ByteString
reply (status, value) =
  "HTTP/1.1 " <> BC.pack (show status) <> " Answer\r\nConnection: close\r\nContent-Length: " <> BC.pack (show (BS.length body)) <> "\r\n\r\n" <> body
  where
    body = BL.toStrict (encode value)

-- | An open issue of the Fund's repository, titled Milestone 2, as GitHub's
-- REST API gives it, cut to some of the fields the bot reads.
milestoneIssue :: UTCTime -> Int -> Text -> Text -> Value
milestoneIssue time number author body =
  object
    [ "number" .= number
    , "title" .= ("Milestone 2" :: Text)
    , "body" .= body
    , "state" .= ("open" :: Text)
    , "user" .= object ["login" .= author]
    , "created_at" .= time
    , "updated_at" .= time
    , "html_url" .= ("https://github.com/canton-foundation/canton-dev-fund/issues/" <> T.pack (show number))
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
    , "html_url" .= ("https://github.com/canton-foundation/canton-dev-fund/issues/" <> T.pack (show issue) <> "#issuecomment-" <> T.pack (show ident))
    ]
