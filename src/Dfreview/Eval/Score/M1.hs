-- | The Milestone 1 grader score: correct lines counted per milestone
-- and in total, against the bar (eval/METHOD.md section 7). A line counts
-- correct when step 2 judges it correct or not useful, and a verdict line
-- must also agree with step 1. The module keeps the counts of one
-- milestone and the totals of many, and says in words whether each reading
-- meets the bar.
module Dfreview.Eval.Score.M1
  ( -- * The bar
    Count (..)
  , atBar
  , m1Bar
  , percent

    -- * One milestone
  , M1Counts (..)
  , m1Milestone

    -- * Totals
  , M1Totals (..)
  , m1Totals
  , m1Lines
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.List (find, nub)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Outcome (acceptable, agrees, botOutcome, verdictFor)
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Sheet (SheetCriterion (..), Step1 (..))
import Dfreview.Eval.Sheet.Reveal (BotLine (..), JudgedLine (..), Judgment (..), LineKind (..), Step2 (..), botLines, linesHash, orderProblem, revealHash)
import Dfreview.Json (recordOptions)
import Dfreview.Types.Verdict (Assessment (..))
import GHC.Generics (Generic)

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

-- | A share as the score prints it, to a tenth of a percent.
percent :: Double -> Text
percent share = T.pack (show (fromIntegral (round (share * 1000) :: Int) / 10 :: Double)) <> "%"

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
-- A step 2 whose lines, or what its reveal recorded, changed since the
-- reveal is refused, so no judged line can be taken out, added or changed.
m1Milestone :: Step1 -> Step2 -> EvalRecord -> Either Text M1Counts
m1Milestone sheet reveal rec = case orderProblem sheet reveal of
  Just why -> Left why
  Nothing
    | step2LinesSha256 reveal /= linesHash (botLines rec) ->
        Left ("step 2 of " <> issue <> " is not the bot's revealed lines")
    | step2LinesSha256 reveal /= linesHash (map revealed judged) ->
        Left ("step 2 of " <> issue <> " does not hold the lines its reveal showed: a line was taken out, added or changed since")
    | step2RevealSha256 reveal /= revealHash reveal ->
        Left ("step 2 of " <> issue <> " is not as its reveal wrote it: what the reveal recorded changed since")
    | otherwise -> Right counts
  where
    issue = T.pack (show (step1Issue sheet))
    revealed l = BotLine{botLineId = judgedLineId l, botLineKind = judgedLineKind l, botLineItem = judgedLineItem l, botLineText = judgedLineText l}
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

-- | The totals as the score prints them: every line, then the verdict lines
-- alone and the other lines alone, each with whether it meets the bar.
m1Lines :: M1Totals -> [Text]
m1Lines totals =
  [ "Milestone 1: " <> reading (m1TotalsAll totals) (m1TotalsMeetsBar totals)
  , "  verdict lines alone: " <> reading (m1TotalsVerdicts totals) (m1TotalsVerdictsMeetBar totals)
  , "  other lines alone: " <> reading (m1TotalsEvidence totals) (m1TotalsEvidenceMeetsBar totals)
  ]
  where
    reading Count{countCorrect = correct, countTotal = total} meetsBar =
      T.pack (show correct)
        <> " of "
        <> T.pack (show total)
        <> " correct, "
        <> (if meetsBar then "meets" else "does not meet")
        <> " the "
        <> percent m1Bar
        <> " bar"

-- | The sum of counts.
sumCounts :: [Count] -> Count
sumCounts cs = Count{countCorrect = sum (map countCorrect cs), countTotal = sum (map countTotal cs)}
