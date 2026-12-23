-- | What the routing reads of a GitHub event payload, and the event it is.
--
-- Only the fields named here are read: the action, the sender, the issue's
-- number, body and author and whether it is a pull request, the comment,
-- the label's name, and the body an edit replaced. Every other field of a
-- payload is ignored.
module Dfreview.Trigger.Payload
  ( Payload
  , eventOf
  , readEvent
  ) where

import Data.Aeson (FromJSON (..), Value, withObject, (.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Fingerprint (normalize)
import Dfreview.Markdown (ownText)
import Dfreview.Trigger.Event (Edit (..), Event (..), Sender (..))

-- | What the routing reads of the payload: only the fields 'eventOf' uses.
data Payload = Payload
  { payloadAction :: Maybe Text
  , payloadSender :: Maybe User
  , payloadIssue :: Maybe Value
  , payloadComment :: Maybe Value
  , payloadLabel :: Maybe Text
  , payloadBodyFrom :: Maybe Text
  -- ^ @changes.body.from@: the text an edit replaced.
  }

data User = User
  { userLogin :: Text
  , userBot :: Bool
  }

instance FromJSON Payload where
  parseJSON = withObject "event payload" $ \o -> do
    action <- o .:? "action"
    sender <- o .:? "sender"
    issue <- o .:? "issue"
    comment <- o .:? "comment"
    label <- o .:? "label" >>= maybe (pure Nothing) (withObject "label" (.: "name"))
    bodyFrom <- o .:? "changes" >>= maybe (pure Nothing) changedFrom
    pure
      Payload
        { payloadAction = action
        , payloadSender = sender
        , payloadIssue = issue
        , payloadComment = comment
        , payloadLabel = label
        , payloadBodyFrom = bodyFrom
        }
    where
      changedFrom = withObject "changes" $ \changes ->
        changes .:? "body" >>= maybe (pure Nothing) (withObject "body" (\body -> body .:? "from"))

instance FromJSON User where
  parseJSON = withObject "user" $ \o -> do
    login <- o .: "login"
    userType <- o .:? "type"
    pure User{userLogin = login, userBot = userType == Just ("Bot" :: Text)}

-- | Parse a payload and apply 'eventOf' to it. A payload that does not
-- parse gives the parser's first line; a payload of an event the bot reads
-- nothing from gives 'Nothing'.
readEvent :: Text -> Value -> Either Text (Maybe Event)
readEvent name value = case Aeson.fromJSON value of
  Aeson.Error message -> Left (T.strip (T.takeWhile (/= '\n') (T.pack message)))
  Aeson.Success payload -> Right (eventOf name payload)

-- | The event an event name and payload are, or 'Nothing' when the event is
-- one the bot reads nothing from. A comment on a pull request is such an
-- event: GitHub sends it as a comment on an issue that carries a
-- @pull_request@ member. The events workflow leaves these out as well.
eventOf :: Text -> Payload -> Maybe Event
eventOf name payload = case name of
  "issue_comment" -> do
    issue <- payloadIssue payload
    comment <- payloadComment payload
    n <- if onPullRequest issue then Nothing else number issue
    let user = payloadSender payload
    (cid, body, author) <- commentOf comment
    case payloadAction payload of
      Just "created" -> Just (CommentCreated n cid body (fromUser user))
      Just "edited" -> Just (CommentEdited n cid (editOf payload body author))
      _ -> Nothing
  "issues" -> do
    issue <- payloadIssue payload
    n <- number issue
    let user = payloadSender payload
    case payloadAction payload of
      Just "opened" -> do
        (body, _author) <- bodyOf issue
        pure (IssueOpened n body (fromUser user))
      Just "edited" -> do
        (body, author) <- bodyOf issue
        pure (IssueEdited n (editOf payload body author))
      Just "labeled" -> do
        label <- payloadLabel payload
        pure (IssueLabeled n (senderLogin (fromUser user)) label)
      _ -> Nothing
  "schedule" -> Just Daily
  _ -> Nothing

-- | The edit a payload gives, from the text as it now is and who wrote it.
editOf :: Payload -> Text -> Text -> Edit
editOf payload body author =
  Edit
    { editBody = body
    , editBy = fromUser (payloadSender payload)
    , editAuthor = author
    , editChanged = bodyChanged payload body
    }

-- | Whether an edit changed the text the review reads.
bodyChanged :: Payload -> Text -> Bool
bodyChanged payload newText = case payloadBodyFrom payload of
  Just oldText -> normalize (ownText oldText) /= normalize (ownText newText)
  Nothing -> False

-- | The event's sender, as the payload's user gives it.
fromUser :: Maybe User -> Sender
fromUser user =
  Sender
    { senderLogin = maybe "" userLogin user
    , senderBot = maybe False userBot user
    }

-- | The issue's body and its author, as the payload's issue gives them.
bodyOf :: Value -> Maybe (Text, Text)
bodyOf value = case parseEither (withObject "issue" $ \o -> (,) <$> o .:? "body" .!= "" <*> o .: "user") value of
  Right (body, user) -> Just (body, userLogin user)
  Left _ -> Nothing

-- | A comment's id, body and author, as the payload's comment gives them.
commentOf :: Value -> Maybe (Int, Text, Text)
commentOf value = case parseEither (withObject "comment" $ \o -> (,,) <$> o .: "id" <*> o .:? "body" .!= "" <*> o .: "user") value of
  Right (cid, body, user) -> Just (cid, body, userLogin user)
  Left _ -> Nothing

-- | The issue's number, as the payload's issue gives it.
number :: Value -> Maybe Int
number value = either (const Nothing) Just (parseEither (withObject "issue" (.: "number")) value)

-- | Whether the payload's issue is a pull request.
onPullRequest :: Value -> Bool
onPullRequest = \case
  Aeson.Object members -> KeyMap.member "pull_request" members
  _ -> False
