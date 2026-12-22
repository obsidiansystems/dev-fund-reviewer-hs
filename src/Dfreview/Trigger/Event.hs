-- | The events of the Fund's repository that the bot reads, as the payload
-- gives them.
--
-- An event carries only what the payload has: the issue's number, the text,
-- who made it, and for an edit who wrote the text and whether the review's
-- text changed. Who is who, and what the event starts, is
-- "Dfreview.Trigger".
module Dfreview.Trigger.Event
  ( Sender (..)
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

-- | An event that could start something. The bodies come as the payload
-- carries them. An edit carries whether the text the review reads changed
-- with it, which the route works out from the payload's @changes.body.from@
-- and the rules of 'Dfreview.Fingerprint.normalize' and
-- 'Dfreview.Markdown.ownText'.
data Event
  = -- | @issue_comment created@: the issue, its comment, who wrote it.
    CommentCreated Int Int Text Sender
  | -- | @issue_comment edited@: the issue, its comment as it now is, who
    -- edited it, who wrote it, and whether the review's text changed.
    CommentEdited Int Int Text Sender Text Bool
  | -- | @issues opened@: the issue, its body, its author.
    IssueOpened Int Text Sender
  | -- | @issues edited@: the issue, its body, who edited it, who wrote
    -- it, and whether the review's text changed.
    IssueEdited Int Text Sender Text Bool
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
  CommentEdited _ _ _ sender _ _ -> Just sender
  IssueOpened _ _ sender -> Just sender
  IssueEdited _ _ sender _ _ -> Just sender
  IssueLabeled _ by _ -> Just (Sender by False)
  Daily -> Nothing
  ManualDispatch _ actor _ _ -> Sender <$> actor <*> pure False
