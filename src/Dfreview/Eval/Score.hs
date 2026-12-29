-- | The scorer: from a run and the grader's sheets it computes agreement
-- per criterion, the share of sent-back milestones caught, and the overall
-- figure the strata weights give, in the summary it writes (eval/METHOD.md
-- section 7).
module Dfreview.Eval.Score
  ( CriterionScore (..)
  , MilestoneScore (..)
  , scoreMilestone
  , Metrics (..)
  , metricsOf
  , Weights (..)
  , overallRate
  , caughtBy
  , flaggedAny
  , Summary (..)
  , summarize
  , summarizeWithM1
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Dfreview.Eval.Composition (Composition)
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Outcome (Acceptable (..), Outcome, acceptable, agrees, botOutcome, outcomeName, verdictFor, verdictOutcome)
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Score.M1 (M1Totals)
import Dfreview.Eval.Sheet (Problem (..), SheetCriterion (..), Step1 (..))
import Dfreview.Json (recordOptions)
import Dfreview.Types.Artifacts (EvidenceArtifact (..))
import Dfreview.Types.Claim (Reason (..), VerifiedClaim (..), reasonOf)
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), ItemState (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import GHC.Generics (Generic)

-- | One criterion's score: what was expected, what the bot said, and
-- whether they agree.
data CriterionScore = CriterionScore
  { criterionScoreId :: Text
  , criterionScoreExpected :: [Text]
  , criterionScoreBot :: Outcome
  , criterionScoreAgree :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON CriterionScore where toJSON = genericToJSON (recordOptions "criterionScore")
instance FromJSON CriterionScore where parseJSON = genericParseJSON (recordOptions "criterionScore")

-- | One milestone's score. A sent-back milestone is caught or not, and an
-- accepted one is flagged or not; both are 'Nothing' on any other.
data MilestoneScore = MilestoneScore
  { milestoneScoreIssue :: Int
  , milestoneScoreStratum :: Maybe Stratum
  , milestoneScoreCriteria :: [CriterionScore]
  , milestoneScoreCaught :: Maybe Bool
  , milestoneScoreCaughtBy :: [Text]
  , milestoneScoreFlagged :: Maybe Bool
  , milestoneScoreError :: Maybe Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON MilestoneScore where toJSON = genericToJSON (recordOptions "milestoneScore")
instance FromJSON MilestoneScore where parseJSON = genericParseJSON (recordOptions "milestoneScore")

-- | Score one milestone: pair the sheet's criteria with the bot's items by
-- id, then apply 'agrees' and the catch rule.
scoreMilestone :: Step1 -> EvalRecord -> MilestoneScore
scoreMilestone sheet rec =
  MilestoneScore
    { milestoneScoreIssue = step1Issue sheet
    , milestoneScoreStratum = step1Stratum sheet
    , milestoneScoreCriteria = criteria
    , milestoneScoreCaught = if step1Stratum sheet == Just SentBack then Just (not (null caughtLines)) else Nothing
    , milestoneScoreCaughtBy = caughtLines
    , milestoneScoreFlagged = if step1Stratum sheet == Just Accepted then Just (flaggedAny claims verdicts evidence) else Nothing
    , milestoneScoreError = recordError rec
    }
  where
    verdicts = maybe [] assessmentVerdicts (recordAssessment rec)
    claims = maybe [] assessmentClaims (recordAssessment rec)
    evidence = recordEvidence rec
    criteria =
      [ let expected = acceptable c
            bot = botOutcome (verdictFor verdicts (sheetCriterionId c))
         in CriterionScore
              { criterionScoreId = sheetCriterionId c
              , criterionScoreExpected = expectedNames expected
              , criterionScoreBot = bot
              , criterionScoreAgree = agrees expected bot
              }
      | c <- step1Criteria sheet
      ]
    expectedNames ok =
      ["heads_up" | acceptableHeadsUp ok]
        <> ["cannot_verify" | acceptableCannotVerify ok]
        <> maybe [] (\v -> [outcomeName (verdictOutcome v)]) (acceptableVerdict ok)
    caughtLines =
      nubOrd
        [ line
        | p <- fromMaybe [] (step1Problems sheet)
        , Just line <- [caughtBy p (map sheetCriterionId (step1Criteria sheet)) claims verdicts evidence]
        ]

-- | Whether a Can't verify verdict gives a reason that lies in the
-- delivery (a private repository, a login wall, nothing found) rather
-- than in the bot's own limits. The reason is that of a claim it cites,
-- since the verdict's own sentence is written for a reader.
blamesDelivery :: [VerifiedClaim] -> ItemVerdict -> Bool
blamesDelivery claims v = verdictVerdict v == CannotVerify && any (`elem` reasons) [PrivateRepository, LoginOrBotWall, NotFoundAfterSearch]
  where
    reasons = [reason | claim <- claims, claimId claim `elem` verdictClaims v, Just reason <- [reasonOf claim]]

-- | How the bot raised one problem of a sent-back milestone, or 'Nothing'
-- when it did not: the catch rule of eval/METHOD.md section 7. The match
-- is on the target, one of the sheet's criteria or else a checklist item,
-- not on the words.
caughtBy :: Problem -> [Text] -> [VerifiedClaim] -> [ItemVerdict] -> Maybe EvidenceArtifact -> Maybe Text
caughtBy p criterionIds claims verdicts evidence
  | target `elem` criterionIds = verdictCatch <|> evidenceCriterionCatch
  | otherwise = checklistCatch
  where
    target = problemTarget p
    verdictCatch = case verdictFor verdicts target of
      Just v
        | verdictVerdict v == NotMet -> Just ("Not met on " <> target)
        | verdictVerdict v == Partly -> Just ("Partly met on " <> target)
        | blamesDelivery claims v -> Just ("Can't verify on " <> target)
      _ -> Nothing
    completeness = evidenceCompleteness <$> evidence
    evidenceCriterionCatch =
      case [c | Just e <- [completeness], c <- completenessCriteria e, criterionEvidenceItem c == target] of
        (c : _)
          | criterionEvidenceState c == NoEvidence -> Just ("the evidence check finds no evidence for " <> target)
          | criterionEvidenceState c == NotDelivered -> Just ("the evidence check reads that " <> target <> " was not delivered")
        _ -> Nothing
    checklistCatch
      | any (\i -> checkedId i == target && checkedState i == Missing) (maybe [] completenessItems completeness) =
          Just ("the evidence check finds " <> target <> " missing")
      | otherwise = Nothing

-- | Whether the bot raised a problem on an accepted milestone anyway: any
-- verdict against the delivery, a criterion without evidence, or a
-- missing checklist item. A missing item counts whether or not it would
-- stop the review, as it does for a catch.
flaggedAny :: [VerifiedClaim] -> [ItemVerdict] -> Maybe EvidenceArtifact -> Bool
flaggedAny claims verdicts evidence =
  any againstDelivery verdicts
    || case evidenceCompleteness <$> evidence of
      Nothing -> False
      Just c ->
        any (\e -> criterionEvidenceState e `elem` [NoEvidence, NotDelivered]) (completenessCriteria c)
          || any (\i -> checkedState i == Missing) (completenessItems c)
  where
    againstDelivery v = verdictVerdict v == NotMet || verdictVerdict v == Partly || blamesDelivery claims v

-- | The figures of a stratum: its milestones, its criteria and how many
-- agree, and the catch and flag counts.
data Metrics = Metrics
  { metricsMilestones :: Int
  , metricsCriteria :: Int
  , metricsAgree :: Int
  , metricsRate :: Maybe Double
  , metricsSentBack :: Int
  , metricsCaught :: Int
  , metricsAccepted :: Int
  , metricsFlagged :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Metrics where toJSON = genericToJSON (recordOptions "metrics")
instance FromJSON Metrics where parseJSON = genericParseJSON (recordOptions "metrics")

-- | The figures of a set of milestone scores.
metricsOf :: [MilestoneScore] -> Metrics
metricsOf ms =
  Metrics
    { metricsMilestones = length ms
    , metricsCriteria = length criteria
    , metricsAgree = agree
    , metricsRate = if null criteria then Nothing else Just (fromIntegral agree / fromIntegral (length criteria))
    , metricsSentBack = length [m | m <- ms, isJust (milestoneScoreCaught m)]
    , metricsCaught = length [m | m <- ms, milestoneScoreCaught m == Just True]
    , metricsAccepted = length [m | m <- ms, isJust (milestoneScoreFlagged m)]
    , metricsFlagged = length [m | m <- ms, milestoneScoreFlagged m == Just True]
    }
  where
    criteria = concatMap milestoneScoreCriteria ms
    agree = length [c | c <- criteria, criterionScoreAgree c]

-- | The eligible issues per stratum when the runs are scored, as the
-- weights of the overall figure.
data Weights = Weights
  { weightsAccepted :: Int
  , weightsSentBack :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Weights where toJSON = genericToJSON (recordOptions "weights")
instance FromJSON Weights where parseJSON = genericParseJSON (recordOptions "weights")

-- | The overall rate: each stratum's rate weighted by its eligible issues
-- (METHOD section 7). Strata without weight or without criteria drop out;
-- with none left, the pooled rate.
overallRate :: Weights -> Metrics -> Metrics -> Metrics -> Maybe Double
overallRate weights pooled accepted sentBack
  | null parts = metricsRate pooled
  | otherwise = Just (sum [w / totalW * r | (w, r) <- parts])
  where
    parts =
      [ (fromIntegral w, r)
      | (w, Just r) <- [(weightsAccepted weights, metricsRate accepted), (weightsSentBack weights, metricsRate sentBack)]
      , w > 0
      ]
    totalW = sum (map fst parts)

-- | The score of a whole run, as @eval/summary.json@ holds it.
data Summary = Summary
  { summaryIssues :: [Int]
  , summaryWeights :: Weights
  , summaryPooled :: Metrics
  , summaryAccepted :: Metrics
  , summarySentBack :: Metrics
  , summaryOverall :: Maybe Double
  , summaryCaught :: (Int, Int)
  , summaryFlagged :: (Int, Int)
  , summaryM1 :: Maybe M1Totals
  , summaryComposition :: Maybe Composition
  -- ^ What the Milestone 1 measurement is made of, when one was scored.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Summary where toJSON = genericToJSON (recordOptions "summary")
instance FromJSON Summary where parseJSON = genericParseJSON (recordOptions "summary")

-- | The summary of a set of milestone scores, with the eligible counts as
-- the weights.
summarize :: Weights -> [MilestoneScore] -> Summary
summarize = summarizeWithM1 Nothing

-- | The summary of a set of milestone scores, with the Milestone 1 totals
-- of the measurement the sheets carry.
summarizeWithM1 :: Maybe M1Totals -> Weights -> [MilestoneScore] -> Summary
summarizeWithM1 m1 weights ms =
  Summary
    { summaryIssues = map milestoneScoreIssue ms
    , summaryWeights = weights
    , summaryPooled = pooled
    , summaryAccepted = accepted
    , summaryComposition = Nothing
    , summarySentBack = sentBack
    , summaryOverall = overallRate weights pooled accepted sentBack
    , summaryCaught = (metricsCaught sentBack, metricsSentBack sentBack)
    , summaryFlagged = (metricsFlagged accepted, metricsAccepted accepted)
    , summaryM1 = m1
    }
  where
    pooled = metricsOf ms
    accepted = metricsOf [m | m <- ms, milestoneScoreStratum m == Just Accepted]
    sentBack = metricsOf [m | m <- ms, milestoneScoreStratum m == Just SentBack]
