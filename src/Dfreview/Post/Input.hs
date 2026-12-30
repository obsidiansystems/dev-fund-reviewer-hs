{-# LANGUAGE ViewPatterns #-}

-- | What one comment is made from, gathered from the artifacts of the jobs
-- before the verify job: the start, the code checks, the evidence check,
-- the model passes, the test host's accepted result, and how the run ended
-- for the board. The verify job builds this record once; the renderer and
-- the posting policy read it and decide from it. Nothing here touches the
-- network: every field is already on disk.
module Dfreview.Post.Input
  ( ReviewData (..)
  , reviewSpec
  , reportRead
  , assessmentOf
  , claimsToReread
  , outcomeOf
  , wasRefunded
  , unjudged
  , evidenceReader
  ) where

import Control.Monad (guard)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , EvidenceArtifact (..)
  , InvestigateArtifact (..)
  , PassCost (..)
  , Spend (..)
  , StaticAnalysisArtifact (..)
  , droppedAsks
  , judgingPasses
  )
import Dfreview.Types.Claim (VerifiedClaim)
import Dfreview.Types.Evidence (Completeness (..), DroppedAsk (..), claimsNamed)
import Dfreview.Types.Milestone (Spec, contextDelivery, contextSpec)
import Dfreview.Types.Run (Mode (..))
import Dfreview.Types.Sandbox (SandboxResult)
import Dfreview.Types.Verdict (Assessment (..))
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

-- | What the milestone is judged by, as the checks read it.
reviewSpec :: ReviewData -> Spec
reviewSpec = contextSpec . checksContext . reviewChecks

-- | Whether the review read a delivery report. Without one no check looked
-- at the delivery, and the comment says so.
reportRead :: ReviewData -> Bool
reportRead = not . null . contextDelivery . checksContext . reviewChecks

-- | The assessment the model passes made, when one was made.
assessmentOf :: ReviewData -> Maybe Assessment
assessmentOf review = reviewAssess review >>= assessAssessment

-- | The claims that the verify job checks again: those of the assessment,
-- and those that show why the evidence check dropped an ask.
claimsToReread :: ReviewData -> [VerifiedClaim]
claimsToReread review =
  foldMap assessmentClaims (assessmentOf review) <> foldMap ofDropped (reviewEvidence review)
  where
    ofDropped evidence =
      [ claim
      | Just made <- [evidenceMap evidence]
      , (_, ask) <- droppedAsks evidence
      , claim <- claimsNamed made (droppedClaims ask)
      ]

-- | The board outcome of a run: a measurement moves nothing, a review the
-- evidence check stopped for wants the evidence-incomplete column, and a
-- run whose model passes delivered an assessment wants the review-posted
-- column. Anything else leaves the board as it is.
outcomeOf :: Mode -> Maybe EvidenceArtifact -> Bool -> Maybe BoardOutcome
outcomeOf mode evidence assessed
  | mode == Measure = Nothing
  | any evidenceStop evidence = Just EvidenceIncomplete
  | assessed = Just ReviewPosted
  | otherwise = Nothing

-- | Whether the run is refunded: it found no delivery report, or the AI
-- review did not run. The grantee is not charged for either. A review that
-- was stopped before it gave a verdict has cost what it cost, so it is
-- charged.
wasRefunded :: ReviewData -> Bool
wasRefunded (reviewEvidence -> Just evidence)
  | completenessNoReport (evidenceCompleteness evidence) = True
  | Just why <- evidenceAiSkipped evidence = skippedByBot (evidenceStop evidence) why
wasRefunded (reviewAssess -> Just assess)
  | isNothing (assessAssessment assess) = not (startedJudging assess)
wasRefunded _ = False

-- | What the comment says that an AI review without a verdict did.
unjudged :: ReviewData -> Text
unjudged review
  | any startedJudging (reviewAssess review) = "did not finish"
  | otherwise = "did not run"

-- | Whether the model answered a pass that judges the criteria.
startedJudging :: AssessArtifact -> Bool
startedJudging = answered . judgingPasses . assessSpend

-- | The model that looked for the evidence, if it answered.
evidenceReader :: ReviewData -> Maybe Text
evidenceReader review = do
  evidence <- reviewEvidence review
  guard (answered (spendPasses (evidenceSpend evidence)))
  evidenceModel evidence

-- | Whether the model answered one of these passes.
answered :: [PassCost] -> Bool
answered = any ((> 0) . passCostTurns)

-- | Whether the bot skipped the AI review for a reason of its own: not a
-- stop the evidence check asked for, which is no fault of the bot, and
-- with a reason that is not blank.
skippedByBot :: Bool -> Text -> Bool
skippedByBot stopped why = not stopped && not (T.null (T.strip why))
