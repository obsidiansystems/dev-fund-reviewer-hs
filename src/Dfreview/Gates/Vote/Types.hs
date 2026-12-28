-- | What the vote gate reads and the values it decides on.
--
-- The vote's state, the gate's compiled settings, one round of voting,
-- what was read of the vote, and the facts the gate gathers from GitHub.
-- The reading is in "Dfreview.Gates.Vote.Read", the settings in
-- "Dfreview.Gates.Vote.Settings", and the decision in
-- "Dfreview.Gates.Vote".
module Dfreview.Gates.Vote.Types
  ( VoteState (..)
  , voteStateName
  , VoteSettings (..)
  , VoteRound (..)
  , VoteView (..)
  , VoteFacts (..)
  ) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time.Clock (UTCTime)
import Dfreview.GitHub (Comment (..))
import Dfreview.Regex (Regex)
import Dfreview.Types.Gate (Level (..))

-- | The vote's state, as the comments or the labels show it.
data VoteState
  = -- | No sign of a vote.
    VoteNone
  | -- | A round is open.
    VoteOpen
  | -- | The last round passed.
    VotePassed
  | -- | The last round did not pass.
    VoteFailed
  | -- | The vote closed, but its result could not be read.
    VoteClosed
  | -- | The last round was cancelled.
    VoteCancelled
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The name of a state in the gate list's level table.
voteStateName :: VoteState -> Text
voteStateName = \case
  VoteNone -> "none"
  VoteOpen -> "open"
  VotePassed -> "passed"
  VoteFailed -> "failed"
  VoteClosed -> "closed"
  VoteCancelled -> "cancelled"

-- | The gate's settings, from its entry in the gate list. The regular
-- expressions are compiled once, when the gate runs.
data VoteSettings = VoteSettings
  { voteApp :: Text
  , voteLabels :: Map Text Text
  -- ^ By state name: which label says it.
  , voteHeadings :: Map Text Text
  -- ^ By kind of comment: @created@, @status@, @closed@, @cancelled@.
  , voteResults :: Map Text Text
  -- ^ @passed@ and @failed@: the words a close says.
  , voteTerms :: Regex
  , voteOpener :: Regex
  , voteInFavor :: [Regex]
  , voteLevels :: Map Text Level
  , voteAlsoFlag :: [Text]
  }

-- | One round of voting: when it opened, by whom, on which comment, and
-- what its terms say.
data VoteRound = VoteRound
  { voteRoundOpenedAt :: UTCTime
  , voteRoundOpenedBy :: Maybe Text
  , voteRoundUrl :: Maybe Text
  , voteRoundDuration :: Maybe Text
  , voteRoundThreshold :: Maybe Text
  , voteRoundEndsBy :: Maybe UTCTime
  }
  deriving (Eq, Show)

-- | What the gate read of the vote: its state, the last round, and, when
-- the comments gave them, the closing and the share in favor.
data VoteView = VoteView
  { voteViewState :: VoteState
  , voteViewFromLabels :: VoteState
  , voteViewFromComments :: Maybe VoteState
  , voteViewMismatch :: Bool
  , voteViewRounds :: Int
  , voteViewRound :: Maybe VoteRound
  , voteViewClosedAt :: Maybe UTCTime
  , voteViewClosedUrl :: Maybe Text
  , voteViewCancelledAt :: Maybe UTCTime
  , voteViewCancelledUrl :: Maybe Text
  , voteViewInFavor :: Maybe Text
  }
  deriving (Eq, Show)

-- | What the gate reads: the issue's labels and the vote app's comments on
-- it, and the labels of the proposal PR.
data VoteFacts = VoteFacts
  { voteFactsLabels :: [Text]
  , voteFactsComments :: Maybe [Comment]
  , voteFactsProposalLabels :: Either Text [Text]
  -- ^ The labels of the proposal PR, none when the issue names no PR, or why
  -- they could not be read.
  , voteFactsLatestReport :: Maybe UTCTime
  -- ^ When the delivery report was posted or last changed.
  }
