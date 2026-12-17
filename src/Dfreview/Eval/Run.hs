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
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Format.ISO8601 (iso8601Show)
import Dfreview.Json (readJsonFile)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..))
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
          , recordChecks = Just c
          , recordEvidence = Just e
          , recordAssessment = Just v
          , recordError = Nothing
          }
