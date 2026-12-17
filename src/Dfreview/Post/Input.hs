{-# LANGUAGE ViewPatterns #-}

-- | What one comment is made from, gathered from the artifacts of the jobs
-- before the verify job: the start, the code checks, the evidence check,
-- the model passes, the test host's accepted result, and how the run ended
-- for the board. The verify job builds this record once; the renderer and
-- the posting policy read it and decide from it. Nothing here touches the
-- network: every field is already on disk.
module Dfreview.Post.Input
  ( ReviewData (..)
  , outcomeOf
  , wasRefunded
  , buildReviewData
  ) where

import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , EvidenceArtifact (..)
  , InvestigateArtifact (..)
  , StaticAnalysisArtifact (..)
  )
import Dfreview.Types.Evidence (Completeness (..))
import Dfreview.Types.Run (Mode (..), RunInfo (..))
import Dfreview.Types.Sandbox (SandboxResult)
import Dfreview.Types.Writes (BoardOutcome (..), StartArtifact (..))

-- | Everything the comment is made from. The accepted result is the test
-- host's answer to this run's plan, or 'Nothing' with a note that says why
-- it was not used.
data ReviewData = ReviewData
  { reviewStart :: StartArtifact
  , reviewChecks :: StaticAnalysisArtifact
  , reviewEvidence :: Maybe EvidenceArtifact
  , reviewInvestigate :: Maybe InvestigateArtifact
  , reviewAssess :: Maybe AssessArtifact
  , reviewResult :: Maybe SandboxResult
  , reviewSandboxNote :: Maybe Text
  -- ^ Why the test host's result was not used, when it was not.
  , reviewLogs :: [Text]
  -- ^ The logs of the accepted result's runs that the run folder holds with
  -- the sha256 the host signed, by name: in GitHub Actions, those the
  -- artifact @dfreview-sandbox@ keeps.
  , reviewBoard :: Maybe BoardOutcome
  -- ^ What the run's outcome asks of the board; 'Nothing' leaves the board
  -- as it is.
  , reviewDailyRuns :: Int
  -- ^ How many runs a grantee may start per day (@config/limits.json@),
  -- which the comment tells them.
  }

-- | The board outcome of a run: a measurement moves nothing, a review the
-- evidence check stopped for wants the evidence-incomplete column, and a
-- run whose model passes delivered an assessment wants the review-posted
-- column. Anything else leaves the board as it is.
outcomeOf :: Mode -> Maybe EvidenceArtifact -> Bool -> Maybe BoardOutcome
outcomeOf mode evidence assessed
  | mode == Measure = Nothing
  | maybe False evidenceStop evidence = Just EvidenceIncomplete
  | assessed = Just ReviewPosted
  | otherwise = Nothing

-- | Whether the run is refunded: it found no delivery report, or the AI
-- review did not run. The grantee is not charged for either.
wasRefunded :: ReviewData -> Bool
wasRefunded (reviewEvidence -> Just evidence)
  | completenessNoReport (evidenceCompleteness evidence) = True
  | Just why <- evidenceAiSkipped evidence = noteOr (evidenceStop evidence) why
wasRefunded (reviewAssess -> Just assess)
  | isNothing (assessAssessment assess) = True
wasRefunded _ = False

-- A stop the evidence check itself asked for is no fault of the bot.
noteOr :: Bool -> Text -> Bool
noteOr True = const False
noteOr False = not . T.null . T.strip

-- | The record of a review, from the daily run limit and the artifacts
-- the jobs before verify wrote. The board outcome is 'outcomeOf' of the
-- run's mode, the evidence check and whether an assessment was made.
buildReviewData
  :: Int
  -> StartArtifact
  -> StaticAnalysisArtifact
  -> Maybe EvidenceArtifact
  -> Maybe InvestigateArtifact
  -> Maybe AssessArtifact
  -> Maybe SandboxResult
  -> Maybe Text
  -> [Text]
  -> ReviewData
buildReviewData dailyRuns start checks evidence investigate assess result sandboxNote logs =
  ReviewData
    { reviewStart = start
    , reviewChecks = checks
    , reviewEvidence = evidence
    , reviewInvestigate = investigate
    , reviewAssess = assess
    , reviewResult = result
    , reviewSandboxNote = sandboxNote
    , reviewLogs = logs
    , reviewBoard =
        outcomeOf
          (runMode (startRun start))
          evidence
          (maybe False (isJust . assessAssessment) assess)
    , reviewDailyRuns = dailyRuns
    }
