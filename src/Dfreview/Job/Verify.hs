-- | The verify job: open every cited source again, drop what the second
-- read does not confirm, render the one comment, apply the posting
-- policy, and write what the publish job and the writer post, with the
-- verdicts as posted for the eval. The job holds no model and no write
-- credential.
module Dfreview.Job.Verify
  ( verifyJob

    -- * Pure parts, for the tests
  , isMeasurement
  , postedAssessment
  , nextState
  ) where

import Control.Monad (forM_, unless)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Artifact (Name (..), writeOutput)
import Dfreview.Config (ThirdParties, loadHostKeys, loadThirdParties)
import Dfreview.Config.Limits (Limits (..), ReviewLimits (..))
import Dfreview.Job.Env (Env (..), passSources, readInput, readOptionalInput, unsignedAllowed, writeResult)
import Dfreview.Job.Sandbox (planOf)
import Dfreview.Post.Input (ReviewData (..), assessmentOf, claimsToReread, outcomeOf, wasRefunded)
import Dfreview.Post.Policy (TagPlan (..), allowedLinks, allowedTags, ccComment, checkPublish, chooseTags, linkProblems)
import Dfreview.Post.Recheck (Rechecked (..), recheck)
import Dfreview.Post.Render (fitComment, fullComment, renderComment)
import Dfreview.Sandbox.Signing (acceptResult)
import Dfreview.State (refundRun, withState)
import Dfreview.Types.Artifacts
  ( AssessArtifact (..)
  , InvestigateArtifact (..)
  , StaticAnalysisArtifact (..)
  )
import Dfreview.Types.Milestone (Criterion (..), IssueRef (..), IssueState (..), Spec (..), contextIssue, contextReportTime, contextSpec)
import Dfreview.Types.Run (Mode (..), RunInfo (..))
import Dfreview.Types.Sandbox (Plan, SandboxResult (..), Signed (..))
import Dfreview.Types.State (BotState (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import Dfreview.Types.Writes
  ( CommentWrite (..)
  , FinalArtifact (..)
  , Reaction (..)
  , StartArtifact (..)
  )
import Dfreview.Verify.Sources (Facts (..), keptLogs)
import System.FilePath ((</>))

-- | The comment of one review, checked once more and written as
-- @final.json@ and @final.md@, and its verdicts as @verdicts.json@. A
-- comment cut to fit is written whole as @full.md@ too, which its note
-- names. A comment that breaks the posting policy fails the job, so
-- nothing of this run is written past its inputs.
verifyJob :: Env -> Bool -> IO FinalArtifact
verifyJob env allowUnsigned = do
  start <- readInput env Start
  checks <- readInput env Checks
  evidence <- readOptionalInput env Evidence
  investigate <- readOptionalInput env Investigate
  assess <- readOptionalInput env Assess
  sandbox <- readOptionalInput env Sandbox
  let plan' = planOf start checks (maybe [] investigateQueued investigate)
  accepted <- traverse (acceptSandbox env allowUnsigned plan') sandbox
  let (result, note) = case accepted of
        Just (Right ok) -> (Just ok, Nothing)
        Just (Left why) -> (Nothing, Just why)
        Nothing -> (Nothing, Nothing)
  kept <- maybe (pure []) (keptLogs (envDir env) . resultRuns) result
  let review =
        ReviewData
          { reviewStart = start
          , reviewChecks = checks
          , reviewEvidence = evidence
          , reviewInvestigate = investigate
          , reviewAssess = assess
          , reviewResult = result
          , reviewSandboxNote = note
          , reviewLogs = kept
          , reviewBoard = outcomeOf (runMode (startRun start)) evidence (isJust (assess >>= assessAssessment))
          , reviewDailyRuns = reviewRunsPerDay (limitsReview (envLimits env))
          }
  rechecked <- recheckedOf env review
  let (plan, board)
        | retrospective review = (noTags, Nothing)
        | otherwise = (tagsOf review rechecked, reviewBoard review)
      cc = ccComment plan
      allowTags = allowedTags (startTagging start) (startChampions start) (startGrantees start)
      state = nextState review (tagPlanFresh plan)
      whole = withState state (renderComment review rechecked)
      body = fitComment (startRun start) whole
      post = not (isMeasurement review)
      problems =
        checkPublish (startIssue start) allowTags body cc
          <> linkProblems (allowedLinks review rechecked) body
  unless (null problems) $
    fail (T.unpack ("the comment breaks the posting policy: " <> T.intercalate "; " problems))
  let final =
        FinalArtifact
          { finalIssue = startIssue start
          , finalRun = runId (startRun start)
          , finalPost = post
          , finalComment = CommentWrite{commentWriteId = startComment start >>= commentWriteId, commentWriteBody = body}
          , finalCc = cc
          , finalAllowTags = allowTags
          , finalBoard = board
          , finalReaction =
              if post
                then (\cid -> Reaction{reactionComment = cid, reactionContent = "rocket"}) <$> runCommentId (startRun start)
                else Nothing
          , finalState = state
          , finalReportChangedAt = contextReportTime (checksContext checks)
          }
  _ <- writeResult env Final final
  _ <- writeResult env Verdicts (postedAssessment review rechecked)
  TIO.writeFile (envDir env </> "final.md") (body <> "\n")
  forM_ (fullComment whole) $ \full -> TIO.writeFile (envDir env </> "full.md") (full <> "\n")
  writeOutput "post" (if post then "true" else "false")
  pure final

-- | Whether this run is a measurement, which posts nothing.
isMeasurement :: ReviewData -> Bool
isMeasurement review = isNothing (reviewBoard review) && runMode (startRun (reviewStart review)) == Measure

-- | Whether the issue is closed. Such a review is retrospective: it tags
-- nobody and leaves the board as it is.
retrospective :: ReviewData -> Bool
retrospective review = issueRefState (contextIssue (checksContext (reviewChecks review))) == Closed

-- | The second read: the sources and facts of the review, then the
-- recheck of every claim that a verdict cites or that shows why the
-- evidence check dropped an ask.
recheckedOf :: Env -> ReviewData -> IO Rechecked
recheckedOf env review = do
  thirdParties <- loadThirdParties (envRoot env)
  let facts = factsOf review thirdParties
      assessment = assessmentOrEmpty review
  sources <- passSources env (reviewStart review) facts
  recheck sources facts (criteriaOf review) assessment{assessmentClaims = claimsToReread review}

-- | The verdicts as the comment posts them, with the claims that the second
-- read confirmed, those of the dropped asks included: what the eval scores
-- and shows the grader.
postedAssessment :: ReviewData -> Rechecked -> Assessment
postedAssessment review rechecked =
  (assessmentOrEmpty review)
    { assessmentVerdicts = recheckedVerdicts rechecked
    , assessmentClaims = Map.elems (recheckedClaims rechecked)
    }

-- | The passes' assessment, or, when they made none, an empty one: no
-- verdicts, no claims.
assessmentOrEmpty :: ReviewData -> Assessment
assessmentOrEmpty = fromMaybe emptyAssessment . assessmentOf
  where
    emptyAssessment = Assessment{assessmentVerdicts = [], assessmentClaims = [], assessmentModel = "", assessmentStopped = Nothing}

-- | The plan of a run that tags no one.
noTags :: TagPlan
noTags = TagPlan{tagPlanTags = [], tagPlanFresh = [], tagPlanItems = []}

-- | What the review already knows, which the claims may point into.
factsOf :: ReviewData -> ThirdParties -> Facts
factsOf review thirdParties =
  Facts
    { factsContext = checksContext (reviewChecks review)
    , factsChecks = checksChecks (reviewChecks review)
    , factsRuns = maybe [] resultRuns (reviewResult review)
    , factsThirdParties = thirdParties
    }

-- | The criteria this milestone is judged by.
criteriaOf :: ReviewData -> [Criterion]
criteriaOf = specCriteria . contextSpec . checksContext . reviewChecks

-- | The test host's result, when one of the host's keys signed it for
-- this run's plan. An unsigned one is taken only where a run outside
-- GitHub Actions allows it.
acceptSandbox :: Env -> Bool -> Plan -> Signed -> IO (Either Text SandboxResult)
acceptSandbox env allowUnsigned plan signed = do
  keys <- loadHostKeys (envRoot env)
  allowed <- unsignedAllowed allowUnsigned
  pure (acceptResult keys allowed plan signed)

-- | Who a run asks for a look: the champions, then the tagging list, for
-- the criteria with a heads-up.
tagsOf :: ReviewData -> Rechecked -> TagPlan
tagsOf review rechecked =
  chooseTags
    (startTagging (reviewStart review))
    (startChampions (reviewStart review))
    (startGrantees (reviewStart review))
    (stateTagged (startState (reviewStart review)))
    (startAreas (reviewStart review))
    headsUps
  where
    headsUps =
      [ (verdictItem v, criterionTextOf (verdictItem v))
      | v <- recheckedVerdicts rechecked
      , verdictVerdict v == HeadsUp
      ]
    criterionTextOf ident = maybe "" criterionText (find ((== ident) . criterionId) criteria)
    criteria = specCriteria (contextSpec (checksContext (reviewChecks review)))

-- | The state the comment carries: the start's, with this run as the last
-- one, the hash of the report the checks read, and everyone the bot has
-- tagged on the issue, this run's first tags included, at most a hundred.
-- A run that found no report, or whose AI review did not run, is refunded.
nextState :: ReviewData -> [Text] -> BotState
nextState review tagged = charged
  where
    start = reviewStart review
    entered =
      (startState start)
        { stateReportHash = Just (checksReportHash (reviewChecks review))
        , stateLastRun = Just (runId (startRun start))
        , stateTagged = take 100 (nubOrd (stateTagged (startState start) <> tagged))
        }
    charged = if wasRefunded review then refundRun (runId (startRun start)) entered else entered
