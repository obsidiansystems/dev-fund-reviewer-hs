-- | One run of the review workflow: what started it, how it is counted and
-- where its page is.
module Dfreview.Types.Run
  ( Trigger (..)
  , triggerWords
  , Mode (..)
  , RunInfo (..)
  , runUrl
  , runPage
  , runLink
  , BotInfo (..)
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Config (fundRepo)
import Dfreview.Json (enumOptions, recordOptions)
import GHC.Generics (Generic)

-- | What started a run.
data Trigger
  = -- | A delivery report was posted.
    ByReport
  | -- | A delivery report was edited.
    ByReportEdit
  | -- | Someone commented @/verify@.
    ByCommand
  | -- | Someone added the start label.
    ByLabel
  | -- | The daily pass found a report no run had reviewed.
    ByDaily
  | -- | Someone dispatched the workflow by hand.
    ByManual
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Trigger where toJSON = genericToJSON (enumOptions "By" '-')
instance FromJSON Trigger where parseJSON = genericParseJSON (enumOptions "By" '-')

-- | How the comment names a trigger.
triggerWords :: Trigger -> Text
triggerWords = \case
  ByReport -> "delivery report"
  ByReportEdit -> "report edit"
  ByCommand -> "`/verify`"
  ByLabel -> "start label"
  ByDaily -> "daily pass"
  ByManual -> "manual run"

data Mode
  = -- | An ordinary review: it posts its comment and sets the board.
    Review
  | -- | A measurement on a past milestone: every criterion is checked,
    -- nothing is posted and the board is left alone.
    Measure
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Mode where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Mode where parseJSON = genericParseJSON (enumOptions "" '-')

data RunInfo = RunInfo
  { runId :: Int
  , runAttempt :: Int
  , runAt :: UTCTime
  , runTrigger :: Trigger
  , runMode :: Mode
  , runStarter :: Maybe Text
  -- ^ The login that started it; nobody for the daily pass.
  , runTeamStaff :: Maybe Bool
  -- ^ The Fund's lists make the starter staff of one of the bot's two
  -- teams. Such a run counts toward no measurement, but for this grant's
  -- own review. 'Nothing' when the lists name no reviewer, and in a start
  -- written before the start recorded it.
  , runForce :: Bool
  -- ^ The run goes on past an incomplete evidence check: a listed
  -- reviewer or the milestone's champion started it with @/verify@ or the
  -- start label, it was started by hand and by nobody in the grantee set,
  -- or it is a measurement.
  , runCharged :: Bool
  -- ^ The run counts toward the grantee's runs of the day.
  , runCommentId :: Maybe Int
  -- ^ The comment that started it, which gets the reaction.
  , runLocal :: Bool
  -- ^ The run is outside GitHub Actions, so it has no run page to link.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON RunInfo where toJSON = genericToJSON (recordOptions "run")
instance FromJSON RunInfo where parseJSON = genericParseJSON (recordOptions "run")

-- | GitHub's page of a GitHub Actions run.
runUrl :: Text -> Int -> Text
runUrl repo run = "https://github.com/" <> repo <> "/actions/runs/" <> T.pack (show run)

-- | The page of the review's own run in GitHub Actions, whose artifacts
-- keep the test host's logs that the sandbox job could fetch; a run
-- outside GitHub Actions has none. The address is the bot's own, not the
-- team's, so the comment may link it.
runPage :: RunInfo -> Maybe Text
runPage run
  | runLocal run = Nothing
  | otherwise = Just (runUrl fundRepo (runId run))

-- | The review's own run as the comment links it: its number, with its
-- page.
runLink :: RunInfo -> Maybe Text
runLink run = (\page -> "run [" <> T.pack (show (runId run)) <> "](" <> page <> ")") <$> runPage run

-- | The bot as it ran: the GitHub App's login and the code's version.
data BotInfo = BotInfo
  { botLogin :: Text
  , botCommit :: Text
  , botVersion :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BotInfo where toJSON = genericToJSON (recordOptions "bot")
instance FromJSON BotInfo where parseJSON = genericParseJSON (recordOptions "bot")
