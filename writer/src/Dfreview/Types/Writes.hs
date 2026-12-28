-- | The types of what the writer program reads and writes: the comment and
-- the reaction to post, and what became of the review for the board. They
-- are also three of the four files of a run folder that the writer opens:
-- @start.json@, @final.json@ and @publish.json@. The type of the fourth,
-- @board.json@, is in "Dfreview.Board". The module stands apart so that the
-- writer imports the types of nothing else.
module Dfreview.Types.Writes
  ( -- * What to write on GitHub
    CommentWrite (..)
  , Reaction (..)
  , BoardOutcome (..)

    -- * The writer's files
  , StartArtifact (..)
  , FinalArtifact (..)
  , PublishRecord (..)
  , reviewWrite
  , writeLine
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Json (enumOptions, recordOptions)
import Dfreview.Types.People (Tagging)
import Dfreview.Types.Run (BotInfo, RunInfo)
import Dfreview.Types.State (BotState)
import GHC.Generics (Generic)

-- | A comment to post, or to edit when its id is known.
data CommentWrite = CommentWrite
  { commentWriteId :: Maybe Int
  , commentWriteBody :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CommentWrite where toJSON = genericToJSON (recordOptions "commentWrite")
instance FromJSON CommentWrite where parseJSON = genericParseJSON (recordOptions "commentWrite")

data Reaction = Reaction
  { reactionComment :: Int
  , reactionContent :: Text
  -- ^ @eyes@, @rocket@, @+1@ or @confused@.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Reaction where toJSON = genericToJSON (recordOptions "reaction")
instance FromJSON Reaction where parseJSON = genericParseJSON (recordOptions "reaction")

-- | The two outcomes that move a milestone on the board. Their column
-- names are in @config/board.json@.
data BoardOutcome = EvidenceIncomplete | ReviewPosted
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON BoardOutcome where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON BoardOutcome where parseJSON = genericParseJSON (enumOptions "" '-')

-- | @start.json@: whether the run goes on, and who is who for all of it.
data StartArtifact = StartArtifact
  { startIssue :: Int
  , startRun :: RunInfo
  , startGo :: Bool
  , startReason :: Text
  -- ^ Why the run goes on or does not, in one sentence.
  , startDeadline :: UTCTime
  -- ^ No model turn and no build starts after it.
  , startAsOf :: Maybe UTCTime
  -- ^ For a measurement of a past milestone: the review sees the issue
  -- only up to this time.
  , startBot :: BotInfo
  , startState :: BotState
  -- ^ The bot's state with this run entered.
  , startComment :: Maybe CommentWrite
  -- ^ The bot comment with its new status line, for the writer to post.
  , startOnFailure :: Maybe CommentWrite
  -- ^ What the writer posts if a later job fails: this run refunded and
  -- a status line that says the run could not finish.
  , startReaction :: Maybe Reaction
  , startGrantees :: [Text]
  , startChampions :: [Text]
  , startReviewers :: [Text]
  -- ^ The listed reviewers' logins, lower case.
  , startTagging :: Tagging
  , startAreas :: [Text]
  -- ^ The SIG areas of the proposal, as keys of the tagging list.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON StartArtifact where toJSON = genericToJSON (recordOptions "start")
instance FromJSON StartArtifact where parseJSON = genericParseJSON (recordOptions "start")

-- | @final.json@: all that the publish job writes. The writer checks it
-- again and adds nothing. When GitHub refuses the comment, it may write
-- 'startOnFailure' instead.
data FinalArtifact = FinalArtifact
  { finalIssue :: Int
  , finalRun :: Int
  , finalPost :: Bool
  -- ^ False for a measurement, which posts nothing.
  , finalComment :: CommentWrite
  , finalCc :: Maybe Text
  -- ^ A second, short comment that tags people for the heads-ups.
  , finalAllowTags :: [Text]
  -- ^ The only logins a cc comment may tag: the champion and the
  -- tagging list.
  , finalBoard :: Maybe BoardOutcome
  , finalReaction :: Maybe Reaction
  , finalState :: BotState
  , finalReportChangedAt :: Maybe UTCTime
  -- ^ When the delivery report last changed. A person's move of the board
  -- Status stands until the report changes after it.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON FinalArtifact where toJSON = genericToJSON (recordOptions "final")
instance FromJSON FinalArtifact where parseJSON = genericParseJSON (recordOptions "final")

-- | @publish.json@: what the writer wrote, or in a dry run would write.
data PublishRecord = PublishRecord
  { publishIssue :: Int
  , publishRun :: Int
  , publishDryRun :: Bool
  , publishWrites :: [Text]
  , publishBoard :: Text
  -- ^ What became of the board Status, in words. It is empty when the
  -- writer stopped with an error. When only the cc comment failed,
  -- 'publishError' also says what became of the Status.
  , publishError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON PublishRecord where toJSON = genericToJSON (recordOptions "publish")
instance FromJSON PublishRecord where parseJSON = genericParseJSON (recordOptions "publish")

-- | What 'publishWrites' calls the review's comment.
reviewWrite :: Text
reviewWrite = "the bot comment"

-- | A line of 'publishWrites' for a comment: what it calls the comment, then
-- what the writer did.
writeLine :: Text -> Text -> Text
writeLine what done = what <> ": " <> done
