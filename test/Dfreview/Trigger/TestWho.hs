-- | Who is who on one milestone issue, for the specs of the commands, of the
-- decision, of the daily pass and of the start job, which decides again.
module Dfreview.Trigger.TestWho (baseWho) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Dfreview.Trigger (Who (..))
import Dfreview.Types.People (Capacity (..))
import Dfreview.Types.State (emptyState)

-- | The facts of an open milestone issue with a report of the grantee set,
-- at noon.
baseWho :: Who
baseWho =
  Who
    { whoIssue = 7
    , whoMilestone = True
    , whoExcluded = False
    , whoOpen = True
    , whoCapacity = \login -> fromMaybe AsOther (lookup (T.toLower login) logins)
    , whoTeamStaff = (== "staff")
    , whoReported = True
    , whoPostedReport = (`elem` ["grantee", "other"])
    , whoCouldBeReport = const True
    , whoBodyCouldBeReport = const True
    , whoReportHash = "hash-of-now"
    , whoState = emptyState 7
    , whoNow = UTCTime (fromGregorian 2026 10 28) (fromRational (12 * 3600))
    , whoRunsPerDay = 3
    , whoBotLogin = "dev-fund-reviewer[bot]"
    , whoStartLabel = "review"
    }

-- | The logins of that issue: the grantee, two reviewers and an outsider.
logins :: [(Text, Capacity)]
logins =
  [ ("grantee", AsGrantee)
  , ("reviewer", AsReviewer)
  , ("staff", AsReviewer) -- a listed reviewer of the bot's own team
  , ("other", AsOther)
  ]
