-- | Today's reviews on all issues, from GitHub's list of the review
-- workflow's runs, and the bot's limit on them.
--
-- A grantee's three runs a day are counted for each milestone issue
-- ('Dfreview.Trigger.Decision.admit'). A grant with many milestones, or
-- many grants at once, could still start more reviews in a day than the
-- Fund wants to pay for. So the start of a review counts the reviews that
-- were dispatched today before it, on all issues, and does not go on past
-- the limit of @config/limits.json@. Nothing is held back for later: the
-- daily pass finds a report that was not reviewed.
--
-- Every dispatched run counts, also one that its own start then refused.
-- The router dispatches only what its rules admit, so such runs are few,
-- and counting them takes one read, where telling them apart would take a
-- read for each run. When the list cannot be read, the limit is taken as
-- reached: a limit on cost must not fail open.
module Dfreview.Trigger.History
  ( WorkflowRun (..)
  , dispatchedBefore
  , capRefusal
  , readRunsOfDay
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime, utctDay)
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (GitHub, describeError, ghGet)

-- | One run of the review workflow, as far as the count reads it.
data WorkflowRun = WorkflowRun
  { workflowRunId :: Int
  , workflowRunCreatedAt :: UTCTime
  }
  deriving stock (Eq, Show)

instance FromJSON WorkflowRun where
  parseJSON = withObject "a workflow run" $ \o -> do
    ident <- o .: "id"
    created <- o .: "created_at"
    pure WorkflowRun{workflowRunId = ident, workflowRunCreatedAt = created}

-- | How many of the listed runs were dispatched on this UTC day before the
-- run that asks. The run that asks is in the list too. Two runs dispatched
-- in the same second count in the order of their ids, so that of two runs
-- at the limit only the later one stops.
dispatchedBefore :: UTCTime -> Int -> [WorkflowRun] -> Int
dispatchedBefore now self runs = length (filter earlier today)
  where
    today = [run | run <- runs, utctDay (workflowRunCreatedAt run) == utctDay now, workflowRunId run /= self]
    mine = case filter ((== self) . workflowRunId) runs of
      run : _ -> workflowRunCreatedAt run
      [] -> now
    earlier run = (workflowRunCreatedAt run, workflowRunId run) < (mine, self)

-- | Why a review does not start, given the limit and the count of today's
-- reviews before it, or why they could not be counted. Nothing when the
-- review is within the limit.
capRefusal :: Int -> Either Text Int -> Maybe Text
capRefusal cap counted = case counted of
  Left why ->
    Just ("Not run: today's reviews could not be counted (" <> why <> "), so the bot's limit of " <> shown <> " reviews a day could not be checked. " <> later)
  Right before
    | before >= cap -> Just ("Not run: the bot's limit of " <> shown <> " reviews a day on all milestones (UTC) is reached. " <> later)
    | otherwise -> Nothing
  where
    shown = T.pack (show cap)
    later = "The next daily pass looks at this issue again."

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
