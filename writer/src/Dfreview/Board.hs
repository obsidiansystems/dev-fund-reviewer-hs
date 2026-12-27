-- | The Dev Fund Milestones board, and the one thing the bot may do to it:
-- set the Status of a milestone issue to one of the two columns that ask
-- people to look. This module decides that from what was read; the reads
-- and the write are in "Dfreview.Board.GitHub". The gate on the champion's
-- endorsement decides from the same view of the board.
module Dfreview.Board
  ( BoardDecision (..)
  , BoardReason (..)
  , BoardView (..)
  , BoardRead
  , StatusChange (..)
  , decideStatus
  , describeDecision
  , describeReason
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Config (BoardConfig (..))
import Dfreview.Json (recordOptions)
import Dfreview.Types.Writes (BoardOutcome (..))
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
  -- ^ A bot account made the change: any GitHub App, or the board's own
  -- automation account.
  , statusChangeAutomated :: Bool
  , statusChangeTo :: Text
  -- ^ The column the item was moved to.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON StatusChange where toJSON = genericToJSON (recordOptions "statusChange")
instance FromJSON StatusChange where parseJSON = genericParseJSON (recordOptions "statusChange")

-- | What the reads got of the issue, its item and the history that matters.
data BoardView = BoardView
  { viewIssueOpen :: Bool
  , viewMilestoneIssue :: Bool
  , viewOnBoard :: Bool
  , viewArchived :: Bool
  , viewCurrentStatus :: Maybe Text
  -- ^ 'Nothing' for an item with no Status.
  , viewStatusChanges :: [StatusChange]
  -- ^ The last changes of the item's Status, newest first.
  , viewReportChangedAt :: Maybe UTCTime
  -- ^ When the delivery report was last posted or edited. The writer fills
  -- this from @final.json@; 'Nothing' counts as unchanged.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BoardView where toJSON = genericToJSON (recordOptions "view")
instance FromJSON BoardView where parseJSON = genericParseJSON (recordOptions "view")

-- | The board as the gates get it: the view, or why it could not be read, in
-- words for the review.
type BoardRead = Either Text BoardView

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
-- theirs, and the report has not changed since.
personMoveStands :: BoardView -> Bool
personMoveStands view = case viewStatusChanges view of
  [] -> False
  latest : _
    | statusChangeByBot latest || statusChangeAutomated latest -> False
    | otherwise -> maybe True (<= statusChangeAt latest) (viewReportChangedAt view)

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
