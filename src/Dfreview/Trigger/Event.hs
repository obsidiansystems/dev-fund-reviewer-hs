-- | The events of the Fund's repository that the bot reads, as the payload
-- gives them.
--
-- An event carries only what the payload has: the issue's number, the text,
-- who made it, and for an edit who wrote the text and whether the review's
-- text changed. Who is who, and what the event starts, is
-- "Dfreview.Trigger".
module Dfreview.Trigger.Event
  ( Sender (..)
  , Edit (..)
  , Event (..)
  , senderOf
  ) where

import Data.Text (Text)
import Dfreview.Types.Run (Mode)

-- | Who made an event, as the payload's user gives it.
data Sender = Sender
  { senderLogin :: Text
  , senderBot :: Bool
  -- ^ The payload says the user is of type @Bot@.
  }
  deriving stock (Eq, Show)

-- | An edit of a comment or of an issue's body.
data Edit = Edit
  { editBody :: Text
  -- ^ The text as it now is.
  , editBy :: Sender
  -- ^ Who edited it.
  , editAuthor :: Text
  -- ^ Who wrote it.
  , editChanged :: Bool
  -- ^ Whether the text the review reads changed with it, which the route
  -- works out from the payload's @changes.body.from@ and the rules of
  -- 'Dfreview.Fingerprint.normalize' and 'Dfreview.Markdown.ownText'.
  }
  deriving stock (Eq, Show)

-- | An event that could start something. The bodies come as the payload
-- carries them.
data Event
  = -- | @issue_comment created@: the issue, its comment, who wrote it.
    CommentCreated Int Int Text Sender
  | -- | @issue_comment edited@: the issue, its comment, the edit.
    CommentEdited Int Int Edit
  | -- | @issues opened@: the issue, its body, its author.
    IssueOpened Int Text Sender
  | -- | @issues edited@: the issue, the edit of its body.
    IssueEdited Int Edit
  | -- | @issues labeled@: the issue, who added the label, its name.
    IssueLabeled Int Text Text
  | -- | @schedule@: the daily pass for one issue.
    Daily
  | -- | @workflow_dispatch@: the issue, its actor, its mode, and the
    -- comment the run names. The daily pass's dispatch names no actor.
    ManualDispatch Int (Maybe Text) Mode (Maybe Int)
  deriving stock (Eq, Show)

-- | The sender an event carries, when it has one.
senderOf :: Event -> Maybe Sender
senderOf = \case
  CommentCreated _ _ _ sender -> Just sender
  CommentEdited _ _ edit -> Just (editBy edit)
  IssueOpened _ _ sender -> Just sender
  IssueEdited _ edit -> Just (editBy edit)
  IssueLabeled _ by _ -> Just (Sender by False)
  Daily -> Nothing
  ManualDispatch _ actor _ _ -> Sender <$> actor <*> pure False
