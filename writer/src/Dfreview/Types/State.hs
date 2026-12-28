-- | The bot's memory of a milestone issue. It has no database: the state is
-- one hidden line of its own comment on the issue ("Dfreview.State" reads
-- and writes that line).
module Dfreview.Types.State
  ( RunEntry (..)
  , BotState (..)
  , emptyState
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Json (recordOptions)
import Dfreview.Types.Run (Trigger)
import GHC.Generics (Generic)

-- | One run the start admitted, or one it took from GitHub's list of the
-- day's runs when the state could not be read.
data RunEntry = RunEntry
  { entryRun :: Int
  , entryAt :: UTCTime
  , entryBy :: Maybe Text
  , entryVia :: Trigger
  , entryCharged :: Bool
  , entryRefunded :: Bool
  -- ^ The run failed for the bot's own reasons or found no report, so it
  -- does not count toward the day's runs after all.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RunEntry where toJSON = genericToJSON (recordOptions "entry")
instance FromJSON RunEntry where parseJSON = genericParseJSON (recordOptions "entry")

data BotState = BotState
  { stateIssue :: Int
  , stateReportHash :: Maybe Text
  -- ^ The hash of the issue body and delivery report that the posted
  -- review read. The daily pass skips an issue whose hash is unchanged.
  , stateLastRun :: Maybe Int
  -- ^ The run that wrote the comment as it stands.
  , stateRuns :: [RunEntry]
  -- ^ Recent runs, newest first. The run limit is counted on these.
  , stateLinked :: [Text]
  -- ^ Report authors a listed reviewer linked to the grant with
  -- @/verify \@login@.
  , stateTagged :: [Text]
  -- ^ Logins the bot has tagged on this issue, so it tags each once.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BotState where toJSON = genericToJSON (recordOptions "state")
instance FromJSON BotState where parseJSON = genericParseJSON (recordOptions "state")

-- | The state of an issue the bot has not reviewed yet.
emptyState :: Int -> BotState
emptyState issue =
  BotState
    { stateIssue = issue
    , stateReportHash = Nothing
    , stateLastRun = Nothing
    , stateRuns = []
    , stateLinked = []
    , stateTagged = []
    }
