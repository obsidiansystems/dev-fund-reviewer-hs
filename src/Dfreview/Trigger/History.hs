-- | Today's reviews on all issues, from GitHub's list of the review
-- workflow's runs, the bot's limit on them, and one issue's runs among them.
--
-- A grantee's three runs a day are counted for each milestone issue
-- ('Dfreview.Trigger.Decision.admit'). A grant with many milestones, or
-- many grants at once, could still start more reviews in a day than the
-- Fund wants to pay for. So the start of a review counts the reviews that
-- were dispatched today before it, on all issues, and does not go on past
-- the limit of @config/limits.json@. Nothing is held back for later: the
-- daily pass finds a report that was not reviewed, and whoever asked for a
-- review asks again.
--
-- Every dispatched run counts, also one that its own start then refused.
-- The router dispatches only what its rules admit, so such runs are few,
-- and counting them takes one read, where telling them apart would take a
-- read for each run. When the list cannot be read, the limit is taken as
-- reached: a limit on cost must not fail open.
--
-- The list also gives an issue's own runs of the day, for when the bot
-- comment's state cannot be read ('rebuiltState'). A run's name tells the
-- issue and what started the run, but not who did, nor what became of it.
-- So every run of the issue counts, unless the daily pass started it: also
-- a listed reviewer's, one by hand, a measurement, and one that was
-- cancelled, refused or refunded. The count can be too high. It is too low
-- only when a run waited past midnight UTC, since the list has the time of
-- the dispatch and a state that of the start, and for a run that GitHub
-- runs again, which keeps the place of its first dispatch.
module Dfreview.Trigger.History
  ( WorkflowRun (..)
  , dispatchedBefore
  , rebuiltState
  , capRefusal
  , readRunsOfDay
  ) where

import Data.Aeson (FromJSON (..), Value (..), withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime, utctDay)
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (GitHub, describeError, ghGet)
import Dfreview.Types.Run (Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)

-- | One run of the review workflow, as far as the count reads it.
data WorkflowRun = WorkflowRun
  { workflowRunId :: Int
  , workflowRunCreatedAt :: UTCTime
  , workflowRunTitle :: Text
  -- ^ The run's name, from the workflow's @run-name@: @dfreview #7 · report@.
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowRun where
  parseJSON = withObject "a workflow run" $ \o -> do
    ident <- o .: "id"
    created <- o .: "created_at"
    title <- o .: "display_title"
    pure WorkflowRun{workflowRunId = ident, workflowRunCreatedAt = created, workflowRunTitle = title}

-- | The listed runs that were dispatched on this UTC day before the run
-- that asks. The run that asks is in the list too. Two runs dispatched in
-- the same second count in the order of their ids, so that of two runs at
-- the limit only the later one stops.
dispatchedBefore :: UTCTime -> Int -> [WorkflowRun] -> [WorkflowRun]
dispatchedBefore now self runs = filter earlier today
  where
    today = [run | run <- runs, utctDay (workflowRunCreatedAt run) == utctDay now, workflowRunId run /= self]
    mine = case filter ((== self) . workflowRunId) runs of
      run : _ -> workflowRunCreatedAt run
      [] -> now
    earlier run = (workflowRunCreatedAt run, workflowRunId run) < (mine, self)

-- | A state for an issue whose own cannot be read, with the issue's runs
-- among these. The rest of a state is not in the list, so it is empty: the
-- linked accounts, the tagged logins, and the hash of the report last
-- reviewed.
rebuiltState :: Int -> [WorkflowRun] -> BotState
rebuiltState issue runs = (emptyState issue){stateRuns = mapMaybe (entryOf issue) runs}

-- | A listed run's entry on the state, when its name is that of a run on
-- the issue.
entryOf :: Int -> WorkflowRun -> Maybe RunEntry
entryOf issue run = do
  word <- T.stripPrefix ("dfreview #" <> T.pack (show issue) <> " · ") (workflowRunTitle run)
  trigger <- parseMaybe parseJSON (String word)
  pure
    RunEntry
      { entryRun = workflowRunId run
      , entryAt = workflowRunCreatedAt run
      , entryBy = Nothing
      , entryVia = trigger
      , entryCharged = trigger /= ByDaily
      , entryRefunded = False
      }

-- | Why a review does not start, given what starts it, the limit and the
-- count of today's reviews before it, or why they could not be counted.
-- Nothing when the review is within the limit. The daily pass makes up for
-- a review of a new or changed report. It starts none that a person asked
-- for, since the report can be one that was reviewed.
capRefusal :: Trigger -> Int -> Either Text Int -> Maybe Text
capRefusal trigger cap counted = case counted of
  Left why ->
    Just ("Not run: today's reviews could not be counted (" <> why <> "), so the bot's limit of " <> shown <> " reviews a day could not be checked. " <> next "later")
  Right before
    | before >= cap -> Just ("Not run: the bot's limit of " <> shown <> " reviews a day on all milestones (UTC) is reached. " <> next "after 00:00 UTC")
    | otherwise -> Nothing
  where
    shown = T.pack (show cap)
    next askAgain
      | trigger `elem` [ByReport, ByReportEdit, ByDaily] = "The next daily pass looks at this issue again."
      | otherwise = "Ask again " <> askAgain <> "."

-- | A page of GitHub's list of a workflow's runs.
newtype RunPage = RunPage [WorkflowRun]

instance FromJSON RunPage where
  parseJSON = withObject "a page of workflow runs" $ \o -> RunPage <$> o .: "workflow_runs"

-- | The dispatched runs of the review workflow that were created on the
-- UTC day of the given time, or why they could not all be read. The list
-- is read in pages of 100, ten at most; a longer list is not counted in
-- part.
readRunsOfDay :: GitHub -> UTCTime -> IO (Either Text [WorkflowRun])
readRunsOfDay gh now = pages 1 []
  where
    day = T.pack (formatTime defaultTimeLocale "%F" now)
    path page =
      "repos/"
        <> fundRepo
        <> "/actions/workflows/dfreview-review.yml/runs?event=workflow_dispatch&exclude_pull_requests=true&created=%3E%3D"
        <> day
        <> "&per_page=100&page="
        <> T.pack (show page)

    pages :: Int -> [WorkflowRun] -> IO (Either Text [WorkflowRun])
    pages page soFar
      | page > 10 = pure (Left "the list has more than 1000 runs")
      | otherwise = do
          answer <- ghGet gh (path page)
          case answer of
            Left problem -> pure (Left (describeError problem))
            Right (RunPage runs)
              | length runs < 100 -> pure (Right (soFar <> runs))
              | otherwise -> pages (page + 1) (soFar <> runs)
