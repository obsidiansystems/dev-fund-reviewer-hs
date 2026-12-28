-- | What one milestone's measurement run left, read from a run folder
-- written by @dfreview review \<n\> --dry-run --mode measure --as-of
-- \<cutoff\>@. The eval reads only the files of the jobs that decide: the
-- checks, the evidence check, and the verdicts as the verify job posts
-- them after its second read.
module Dfreview.Eval.Run
  ( EvalRecord (..)
  , readRecord
  , evalRecordIssue
  , evalRecordCutoff
  , cutoffProblem
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Dfreview.Json (readJsonFile)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Run (RunInfo (..))
import Dfreview.Types.Verdict (Assessment)
import Dfreview.Types.Writes (StartArtifact (..))
import System.FilePath ((</>))

-- | What one milestone's run left. 'recordChecks' and 'recordEvidence'
-- are what the sheets read; 'recordAssessment' is the bot's verdicts,
-- which only a reveal sheet may see.
data EvalRecord = EvalRecord
  { recordIssue :: Int
  , recordCutoff :: Maybe Text
  -- ^ The time the run saw the issue up to, as the start artifact holds it.
  , recordStarter :: Maybe Text
  -- ^ Who started the run, as the start artifact holds it.
  , recordTeamStaff :: Bool
  -- ^ The start found the starter to be staff of either team, or did not
  -- record whether they are.
  , recordChecks :: Maybe StaticAnalysisArtifact
  , recordEvidence :: Maybe EvidenceArtifact
  , recordAssessment :: Maybe Assessment
  , recordError :: Maybe Text
  -- ^ Why the run failed, if it did: every criterion then counts as missing.
  }
  deriving stock (Eq, Show)

-- | The issue the record is of.
evalRecordIssue :: EvalRecord -> Int
evalRecordIssue = recordIssue

-- | The cutoff the run was given, as an ISO time. The bot sees the issue
-- only up to it.
evalRecordCutoff :: EvalRecord -> Maybe Text
evalRecordCutoff = recordCutoff

-- | Why a run did not see the milestone as its sheet did; 'Nothing' when
-- it did. Its cutoff must be the one step 1 was made at and, where the
-- frame has it, the time of the first delivery comment (eval/METHOD.md
-- section 6): a run past it read the reviewers' later comments.
cutoffProblem :: Maybe UTCTime -> Maybe Text -> EvalRecord -> Maybe Text
cutoffProblem delivered sheetCutoff rec
  | recordCutoff rec /= sheetCutoff =
      Just ("the run of " <> issue <> " saw the issue " <> upTo (recordCutoff rec) <> ", and step 1 " <> upTo sheetCutoff)
  | Just at <- delivered
  , recordCutoff rec /= Just (T.pack (iso8601Show at)) =
      Just ("the run of " <> issue <> " saw the issue " <> upTo (recordCutoff rec) <> ", not up to its first delivery comment at " <> T.pack (iso8601Show at))
  | otherwise = Nothing
  where
    issue = T.pack (show (recordIssue rec))
    upTo = maybe "as it is now" ("up to " <>)

-- | Read one milestone's record from a run folder. A file a job did not
-- write stays 'Nothing'.
readRecord :: FilePath -> IO (Either Text EvalRecord)
readRecord dir = do
  start <- readJsonFile (dir </> "start.json")
  checks <- readJsonFile (dir </> "checks.json")
  evidence <- readJsonFile (dir </> "evidence.json")
  posted <- readJsonFile (dir </> "verdicts.json")
  pure $ case (start, checks, evidence, posted) of
    (Left err, _, _, _) -> Left err
    (_, Left err, _, _) -> Left err
    (_, _, Left err, _) -> Left err
    (_, _, _, Left err) -> Left err
    (Right s, Right c, Right e, Right v) ->
      Right
        EvalRecord
          { recordIssue = startIssue s
          , recordCutoff = fmap (T.pack . iso8601Show) (startAsOf s)
          , recordStarter = runStarter (startRun s)
          , recordTeamStaff = runTeamStaff (startRun s) /= Just False
          , recordChecks = Just c
          , recordEvidence = Just e
          , recordAssessment = Just v
          , recordError = Nothing
          }
