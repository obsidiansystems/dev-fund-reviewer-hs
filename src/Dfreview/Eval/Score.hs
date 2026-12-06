-- | The scorer: from a run and the grader's sheets it computes agreement
-- per criterion, the share of sent-back milestones caught, the overall
-- figure the strata weights give, and the Milestone 1 grader score
-- (eval/METHOD.md sections 4 and 7).
module Dfreview.Eval.Score
  ( -- * What the bot said
    Outcome (..)
  , outcomeName
  , botOutcome

    -- * What agrees
  , Acceptable (..)
  , acceptable
  , agrees

    -- * Per milestone
  , CriterionScore (..)
  , MilestoneScore (..)
  , scoreMilestone

    -- * Agreement
  , Metrics (..)
  , metricsOf
  , Weights (..)
  , overallRate

    -- * The catch rule
  , caughtBy
  , flaggedAny

    -- * The Milestone 1 grader score
  , Count (..)
  , atBar
  , m1Bar
  , M1Counts (..)
  , m1Milestone
  , M1Totals (..)
  , m1Totals

    -- * The summary
  , Summary (..)
  , summarize
  , summarizeWithM1
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.List (find, nub)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Composition (Composition)
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Sheet (GraderVerdict (..), Problem (..), SheetCriterion (..), Step1 (..))
import Dfreview.Eval.Sheet.Reveal (JudgedLine (..), Judgment (..), LineKind (..), Step2 (..), botLines, linesHash, orderProblem)
import Dfreview.Json (enumOptions, recordOptions)
import Dfreview.Types.Artifacts (EvidenceArtifact (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), ItemState (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import GHC.Generics (Generic)

-- | What the bot said about a criterion: a verdict, a heads-up, or nothing.
data Outcome = OutcomeMet | OutcomePartly | OutcomeNotMet | OutcomeCannotVerify | OutcomeHeadsUp | OutcomeMissing
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Outcome where toJSON = genericToJSON (enumOptions "Outcome" '_')
instance FromJSON Outcome where parseJSON = genericParseJSON (enumOptions "Outcome" '_')

-- | The outcome's name, as the sheets and the summary write it.
outcomeName :: Outcome -> Text
outcomeName = \case
  OutcomeMet -> "met"
  OutcomePartly -> "partly"
  OutcomeNotMet -> "not_met"
  OutcomeCannotVerify -> "cannot_verify"
  OutcomeHeadsUp -> "heads_up"
  OutcomeMissing -> "missing"

-- | The bot's outcome for a paired item: its verdict, or nothing. A
-- measurement checks every criterion, so a missing verdict is a result.
botOutcome :: Maybe ItemVerdict -> Outcome
botOutcome = maybe OutcomeMissing (verdictOutcome . verdictVerdict)

verdictOutcome :: Verdict -> Outcome
verdictOutcome = \case
  Met -> OutcomeMet
  Partly -> OutcomePartly
  NotMet -> OutcomeNotMet
  CannotVerify -> OutcomeCannotVerify
  HeadsUp -> OutcomeHeadsUp

-- | The bot's verdict on one item, if it gave one.
verdictFor :: [ItemVerdict] -> Text -> Maybe ItemVerdict
verdictFor verdicts item = find ((== item) . verdictItem) verdicts

-- | The outcomes of the bot that agree with step 1 of the sheet on a
-- criterion: a heads-up where deciding it needs a quality call, Can't
-- verify where the bot could not have checked it, and the grader's own
-- verdict where no quality call is needed. A missing verdict never agrees.
data Acceptable = Acceptable
  { acceptableHeadsUp :: Bool
  , acceptableCannotVerify :: Bool
  , acceptableVerdict :: Maybe Verdict
  }
  deriving stock (Eq, Show)

-- | The outcomes step 1 accepts for one criterion.
acceptable :: SheetCriterion -> Acceptable
acceptable c =
  Acceptable
    { acceptableHeadsUp = qualityCall
    , acceptableCannotVerify = sheetCriterionCheckable c == Just False
    , acceptableVerdict = if qualityCall then Nothing else verdictOf =<< sheetCriterionVerdict c
    }
  where
    qualityCall = sheetCriterionQualityCall c == Just True
    verdictOf = \case
      GraderMet -> Just Met
      GraderPartly -> Just Partly
      GraderNotMet -> Just NotMet
      GraderCannotVerify -> Nothing

-- | Whether the bot's outcome is one step 1 accepts.
agrees :: Acceptable -> Outcome -> Bool
agrees ok outcome = case outcome of
  OutcomeHeadsUp -> acceptableHeadsUp ok
  OutcomeCannotVerify -> acceptableCannotVerify ok
  OutcomeMissing -> False
  OutcomeMet -> acceptableVerdict ok == Just Met
  OutcomePartly -> acceptableVerdict ok == Just Partly
  OutcomeNotMet -> acceptableVerdict ok == Just NotMet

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
    , milestoneScoreFlagged = if step1Stratum sheet == Just Accepted then Just (flaggedAny verdicts evidence) else Nothing
    , milestoneScoreError = recordError rec
    }
  where
    verdicts = maybe [] assessmentVerdicts (recordAssessment rec)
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
      nub
        [ line
        | p <- fromMaybe [] (step1Problems sheet)
        , Just line <- [caughtBy p (map sheetCriterionId (step1Criteria sheet)) verdicts evidence]
        ]

-- | Whether a Can't verify verdict gives a reason that lies in the
-- delivery (a private repository, a login wall, nothing found) rather
-- than in the bot's own limits.
blamesDelivery :: ItemVerdict -> Bool
blamesDelivery v =
  verdictVerdict v == CannotVerify
    && any (`T.isInfixOf` verdictReason v) ["PRIVATE_REPOSITORY", "LOGIN_OR_BOT_WALL", "NOT_FOUND_AFTER_SEARCH"]

-- | How the bot raised one problem of a sent-back milestone, or 'Nothing'
-- when it did not: the catch rule of eval/METHOD.md section 7. The match
-- is on the target, one of the sheet's criteria or else a checklist item,
-- not on the words.
caughtBy :: Problem -> [Text] -> [ItemVerdict] -> Maybe EvidenceArtifact -> Maybe Text
caughtBy p criterionIds verdicts evidence
  | target `elem` criterionIds = verdictCatch <> evidenceCriterionCatch
  | otherwise = checklistCatch
  where
    target = problemTarget p
    verdictCatch = case verdictFor verdicts target of
      Just v
        | verdictVerdict v == NotMet -> Just ("Not met on " <> target)
        | verdictVerdict v == Partly -> Just ("Partly met on " <> target)
        | blamesDelivery v -> Just ("Can't verify on " <> target)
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
flaggedAny :: [ItemVerdict] -> Maybe EvidenceArtifact -> Bool
flaggedAny verdicts evidence =
  any againstDelivery verdicts
    || case evidenceCompleteness <$> evidence of
      Nothing -> False
      Just c ->
        any (\e -> criterionEvidenceState e `elem` [NoEvidence, NotDelivered]) (completenessCriteria c)
          || any (\i -> checkedState i == Missing) (completenessItems c)
  where
    againstDelivery v = verdictVerdict v `elem` [NotMet, Partly] || blamesDelivery v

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

-- | The eligible issues per stratum at the freeze, as the weights of the
-- overall figure.
data Weights = Weights
  { weightsAccepted :: Int
  , weightsSentBack :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Weights where toJSON = genericToJSON (recordOptions "weights")
instance FromJSON Weights where parseJSON = genericParseJSON (recordOptions "weights")

-- | The overall rate: each stratum's rate weighted by its eligible issues
-- (METHOD section 4). Strata without weight or without criteria drop out;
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

-- | How many lines of one kind were judged, and how many were correct.
data Count = Count
  { countCorrect :: Int
  , countTotal :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Count where toJSON = genericToJSON (recordOptions "count")
instance FromJSON Count where parseJSON = genericParseJSON (recordOptions "count")

-- | At least 85% correct, in whole numbers so that 102 of 120 meets 85%;
-- no line at all meets nothing.
atBar :: Count -> Bool
atBar c = countTotal c > 0 && countCorrect c * 100 >= countTotal c * 85

-- | The bar of the Milestone 1 row: 0.85.
m1Bar :: Double
m1Bar = 0.85

-- | The three counts of one milestone's judged lines.
data M1Counts = M1Counts
  { m1CountAll :: Count
  , m1CountVerdicts :: Count
  , m1CountEvidence :: Count
  , m1CountUnjudged :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON M1Counts where toJSON = genericToJSON (recordOptions "m1Counts")
instance FromJSON M1Counts where parseJSON = genericParseJSON (recordOptions "m1Counts")

-- | One milestone of the Milestone 1 measurement, scored line by line.
-- Every line is correct only when step 2 judges it correct or not useful;
-- a verdict line must also agree with step 1. A criterion the bot gave no
-- verdict is a wrong verdict line: a measurement checks every criterion.
m1Milestone :: Step1 -> Step2 -> EvalRecord -> Either Text M1Counts
m1Milestone sheet reveal rec = case orderProblem sheet reveal of
  Just why -> Left why
  Nothing
    | step2LinesSha256 reveal /= linesHash (botLines rec) ->
        Left ("step 2 of " <> T.pack (show (step1Issue sheet)) <> " is not the bot's revealed lines")
    | otherwise -> Right counts
  where
    verdicts = maybe [] assessmentVerdicts (recordAssessment rec)
    goodJudgment l = judgedLineJudgment l `elem` [Just JudgmentCorrect, Just JudgmentNotUseful]
    verdictCorrect l =
      goodJudgment l && case judgedLineItem l of
        Nothing -> False
        Just item -> case find ((== item) . sheetCriterionId) (step1Criteria sheet) of
          Nothing -> False
          Just ref -> agrees (acceptable ref) (botOutcome (verdictFor verdicts item))
    judged = step2Lines reveal
    verdictLines = [l | l <- judged, judgedLineKind l == VerdictLine]
    evidenceLines = [l | l <- judged, judgedLineKind l /= VerdictLine]
    missingCriteria =
      [ c
      | c <- step1Criteria sheet
      , not (any (\l -> judgedLineItem l == Just (sheetCriterionId c)) verdictLines)
      ]
    verdictCount = Count{countCorrect = length (filter verdictCorrect verdictLines), countTotal = length verdictLines + length missingCriteria}
    evidenceCount = Count{countCorrect = length (filter goodJudgment evidenceLines), countTotal = length evidenceLines}
    counts =
      M1Counts
        { m1CountAll = sumCounts [verdictCount, evidenceCount]
        , m1CountVerdicts = verdictCount
        , m1CountEvidence = evidenceCount
        , m1CountUnjudged = length [l | l <- judged, isNothing (judgedLineJudgment l)]
        }

-- | The totals of the Milestone 1 measurement: the three readings of the
-- bar, and what is still unjudged.
data M1Totals = M1Totals
  { m1TotalsAll :: Count
  , m1TotalsVerdicts :: Count
  , m1TotalsEvidence :: Count
  , m1TotalsMeetsBar :: Bool
  , m1TotalsVerdictsMeetBar :: Bool
  , m1TotalsEvidenceMeetsBar :: Bool
  , m1TotalsUnjudged :: Int
  , m1TotalsBarsDiverge :: Bool
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON M1Totals where toJSON = genericToJSON (recordOptions "m1Totals")
instance FromJSON M1Totals where parseJSON = genericParseJSON (recordOptions "m1Totals")

-- | The totals of a set of milestones' line counts. No line at all meets
-- nothing.
m1Totals :: [M1Counts] -> M1Totals
m1Totals counts =
  M1Totals
    { m1TotalsAll = allCount
    , m1TotalsVerdicts = verdictCount
    , m1TotalsEvidence = evidenceCount
    , m1TotalsMeetsBar = atBar allCount
    , m1TotalsVerdictsMeetBar = atBar verdictCount
    , m1TotalsEvidenceMeetsBar = atBar evidenceCount
    , m1TotalsUnjudged = sum (map m1CountUnjudged counts)
    , m1TotalsBarsDiverge = length (nub bars) > 1
    }
  where
    allCount = sumCounts (map m1CountAll counts)
    verdictCount = sumCounts (map m1CountVerdicts counts)
    evidenceCount = sumCounts (map m1CountEvidence counts)
    bars = map atBar [allCount, verdictCount, evidenceCount]

-- | The sum of counts.
sumCounts :: [Count] -> Count
sumCounts cs = Count{countCorrect = sum (map countCorrect cs), countTotal = sum (map countTotal cs)}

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
