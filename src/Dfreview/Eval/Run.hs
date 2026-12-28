-- | What one milestone's measurement run left, read from a run folder
-- written by @dfreview review \<n\> --dry-run --mode measure --as-of
-- \<cutoff\>@. The eval reads only the files of the jobs that decide: the
-- checks, the evidence check, and the verdicts as the verify job posts
-- them after its second read.
module Dfreview.Eval.Run
  ( EvalRecord (..)
  , readRecord
  , recordOf
  , cutoffProblem
  ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Dfreview.Eval.Frame (formatInstant)
import Dfreview.Json (readJsonFile)
import Dfreview.Text (showText)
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

-- | Why a run did not see the milestone as its sheet did; 'Nothing' when
-- it did. Its cutoff must be the one step 1 was made at and, where the
-- frame has it, the time of the first delivery comment (eval/METHOD.md
-- section 6): a run past it read the reviewers' later comments.
cutoffProblem :: Maybe UTCTime -> Maybe Text -> EvalRecord -> Maybe Text
cutoffProblem delivered sheetCutoff rec
  | recordCutoff rec /= sheetCutoff =
      Just ("the run of " <> issue <> " saw the issue " <> upTo (recordCutoff rec) <> ", and step 1 " <> upTo sheetCutoff)
  | Just deliveredAt <- formatInstant <$> delivered
  , recordCutoff rec /= Just deliveredAt =
      Just ("the run of " <> issue <> " saw the issue " <> upTo (recordCutoff rec) <> ", not up to its first delivery comment at " <> deliveredAt)
  | otherwise = Nothing
  where
    issue = showText (recordIssue rec)
    upTo = maybe "as it is now" ("up to " <>)

-- | Read one milestone's record from a run folder: the IO around
-- 'recordOf'. The first file that cannot be read gives the error.
readRecord :: FilePath -> IO (Either Text EvalRecord)
readRecord dir = do
  start <- readJsonFile (dir </> "start.json")
  checks <- readJsonFile (dir </> "checks.json")
  evidence <- readJsonFile (dir </> "evidence.json")
  posted <- readJsonFile (dir </> "verdicts.json")
  pure (recordOf <$> start <*> checks <*> evidence <*> posted)

-- | The record of a run, from what its start, checks, evidence check and
-- verify job wrote. A start that does not record whether staff of either
-- team started the run cannot show that none did, so it counts as staff.
recordOf :: StartArtifact -> StaticAnalysisArtifact -> EvidenceArtifact -> Assessment -> EvalRecord
recordOf start checks evidence assessment =
  EvalRecord
    { recordIssue = startIssue start
    , recordCutoff = formatInstant <$> startAsOf start
    , recordStarter = runStarter (startRun start)
    , recordTeamStaff = runTeamStaff (startRun start) /= Just False
    , recordChecks = Just checks
    , recordEvidence = Just evidence
    , recordAssessment = Just assessment
    , recordError = Nothing
    }
