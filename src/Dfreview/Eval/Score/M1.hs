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
  , barPercent
  , m1Bar
  , percent

    -- * One milestone
  , M1Counts (..)
  , m1Milestone
  , asBotLine

    -- * Totals
  , M1Totals (..)
  , m1Totals
  , m1Lines
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Dfreview.Eval.Outcome (acceptable, agrees, botOutcome, verdictFor)
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Sheet (SheetCriterion (..), Step1 (..))
import Dfreview.Eval.Sheet.Reveal (BotLine (..), JudgedLine (..), Judgment (..), LineKind (..), Step2 (..), botLines, linesHash, orderProblem, revealHash)
import Dfreview.Json (recordOptions)
import Dfreview.Text (showText)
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

-- | Counts add up field by field.
instance Semigroup Count where
  a <> b = Count{countCorrect = countCorrect a + countCorrect b, countTotal = countTotal a + countTotal b}

instance Monoid Count where
  mempty = Count{countCorrect = 0, countTotal = 0}

-- | The bar of the Milestone 1 row, in percent.
barPercent :: Int
barPercent = 85

-- | At least 'barPercent' correct, in whole numbers so that 102 of 120
-- meets 85%; no line at all meets nothing.
atBar :: Count -> Bool
atBar c = countTotal c > 0 && countCorrect c * 100 >= countTotal c * barPercent

-- | The bar of the Milestone 1 row as a share: 0.85.
m1Bar :: Double
m1Bar = fromIntegral barPercent / 100

-- | A share as the score prints it, to a tenth of a percent.
percent :: Double -> Text
percent share = showText (fromIntegral (round (share * 1000) :: Int) / 10 :: Double) <> "%"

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
    | step2LinesSha256 reveal /= linesHash (map asBotLine judged) ->
        Left ("step 2 of " <> issue <> " does not hold the lines its reveal showed: a line was taken out, added or changed since")
    | step2RevealSha256 reveal /= revealHash reveal ->
        Left ("step 2 of " <> issue <> " is not as its reveal wrote it: what the reveal recorded changed since")
    | otherwise -> Right counts
  where
    issue = showText (step1Issue sheet)
    verdicts = maybe [] assessmentVerdicts (recordAssessment rec)
    criteria = Map.fromList [(sheetCriterionId c, c) | c <- step1Criteria sheet]
    goodJudgment l = judgedLineJudgment l `elem` [Just JudgmentCorrect, Just JudgmentNotUseful]
    -- a verdict line without an item, or on no criterion of step 1, is wrong
    verdictCorrect l =
      goodJudgment l
        && fromMaybe
          False
          ( do
              item <- judgedLineItem l
              ref <- Map.lookup item criteria
              pure (agrees (acceptable ref) (botOutcome (verdictFor verdicts item)))
          )
    judged = step2Lines reveal
    -- every line that is not a verdict's: evidence, gate and check lines
    (verdictLines, otherLines) = partition ((== VerdictLine) . judgedLineKind) judged
    withVerdictLine = Set.fromList (mapMaybe judgedLineItem verdictLines)
    missingCriteria = length [c | c <- step1Criteria sheet, sheetCriterionId c `Set.notMember` withVerdictLine]
    verdictCount = Count{countCorrect = length (filter verdictCorrect verdictLines), countTotal = length verdictLines + missingCriteria}
    otherCount = Count{countCorrect = length (filter goodJudgment otherLines), countTotal = length otherLines}
    counts =
      M1Counts
        { m1CountAll = verdictCount <> otherCount
        , m1CountVerdicts = verdictCount
        , m1CountEvidence = otherCount
        , m1CountUnjudged = length [l | l <- judged, isNothing (judgedLineJudgment l)]
        }

-- | The bot's line a judged line was revealed from: the line without the
-- grader's judgment and note, which is what step 2's hash of its lines
-- covers.
asBotLine :: JudgedLine -> BotLine
asBotLine l = BotLine{botLineId = judgedLineId l, botLineKind = judgedLineKind l, botLineItem = judgedLineItem l, botLineText = judgedLineText l}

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
    , m1TotalsBarsDiverge = or bars && not (and bars)
    }
  where
    allCount = foldMap m1CountAll counts
    verdictCount = foldMap m1CountVerdicts counts
    evidenceCount = foldMap m1CountEvidence counts
    -- the readings diverge when some meet the bar and some do not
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
      showText correct
        <> " of "
        <> showText total
        <> " correct, "
        <> (if meetsBar then "meets" else "does not meet")
        <> " the "
        <> percent m1Bar
        <> " bar"
