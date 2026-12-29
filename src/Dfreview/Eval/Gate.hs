-- | The eval gate: what CI holds a pull request to. The tolerance gate
-- holds a run of the held-out 20 to the baseline, refusing to compare a
-- score of other milestones than the baseline's, and failing a change that
-- drops agreement or the catch share beyond the tolerance. The score
-- requirement asks a fresh score for any change to the instructions or the
-- model (eval/METHOD.md section 8).
module Dfreview.Eval.Gate
  ( -- * The tolerance gate
    GateOutcome (..)
  , Baseline (..)
  , BaselineFile (..)
  , toleranceGate
  , compareScores

    -- * What needs a score
  , instructionDirs
  , notInstructions
  , agentDir
  , scoreNeededPaths
  , needsScore
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config.Limits (Tolerance (..))
import Dfreview.Eval.Score (Summary (..), Weights (..))
import Dfreview.Text (showText)
import GHC.Generics (Generic)

-- | What the gate says, and why.
data GateOutcome
  = -- | The score is held to the baseline and did not drop beyond the
    -- tolerance.
    GatePass
  | -- | The score dropped beyond the tolerance: the change is refused.
    GateFail [Text]
  | -- | The two do not compare: other milestones, other weights, or no
    -- baseline yet.
    GateRefuse [Text]
  deriving stock (Eq, Show)

-- | The score each later run of the held-out 20 is held to,
-- @eval/baseline.json@. It is null until the first graded run.
data Baseline = Baseline
  { baselineSetAt :: Text
  , baselineIssues :: [Int]
  , baselineWeights :: Weights
  , baselineOverall :: Maybe Double
  , baselineCaughtK :: Int
  , baselineCaughtN :: Int
  , baselineReferenceSha256 :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Baseline where
  toJSON b =
    object
      [ "setAt" .= baselineSetAt b
      , "issues" .= baselineIssues b
      , "referenceSha256" .= baselineReferenceSha256 b
      , "weights" .= baselineWeights b
      , "agreement" .= object ["overall" .= baselineOverall b]
      , "caught" .= object ["k" .= baselineCaughtK b, "n" .= baselineCaughtN b]
      ]

instance FromJSON Baseline where
  parseJSON = withObject "Baseline" $ \o ->
    Baseline
      <$> o .: "setAt"
      <*> o .: "issues"
      <*> o .: "weights"
      <*> (o .: "agreement" >>= (.:? "overall"))
      <*> (o .: "caught" >>= (.: "k"))
      <*> (o .: "caught" >>= (.: "n"))
      <*> o .: "referenceSha256"

-- | The file @eval/baseline.json@, whose baseline may be null.
data BaselineFile = BaselineFile
  { baselineFileVersion :: Int
  , baselineFileNote :: Maybe Text
  , baselineFileBaseline :: Maybe Baseline
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BaselineFile where
  toJSON b =
    object
      [ "version" .= baselineFileVersion b
      , "note" .= baselineFileNote b
      , "baseline" .= baselineFileBaseline b
      ]

instance FromJSON BaselineFile where
  parseJSON = withObject "BaselineFile" $ \o ->
    BaselineFile <$> o .: "version" <*> o .:? "note" <*> o .:? "baseline"

-- | The tolerance gate for a summary against a baseline. It refuses to
-- compare when the summary's issue set differs from the baseline's or the
-- weights differ, and fails when agreement dropped by more than
-- 'toleranceAgreementPoints' percentage points or the caught count fell by
-- 'toleranceFewerCaught' or more.
toleranceGate :: Tolerance -> Maybe Baseline -> Summary -> GateOutcome
toleranceGate tolerance baseline summary = case baseline of
  Nothing -> GateRefuse ["eval/baseline.json has no baseline yet; set it from the first graded run of the held-out 20"]
  Just b
    | sort (summaryIssues summary) /= sort (baselineIssues b) ->
        GateRefuse ["this score is of other milestones than the baseline, so the two do not compare. Score all of eval/heldout.json"]
    | summaryWeights summary /= baselineWeights b ->
        GateRefuse
          [ "the strata are weighted "
              <> showText (weightsAccepted (summaryWeights summary))
              <> " accepted to "
              <> showText (weightsSentBack (summaryWeights summary))
              <> " sent back, the baseline "
              <> showText (weightsAccepted (baselineWeights b))
              <> " to "
              <> showText (weightsSentBack (baselineWeights b))
              <> ", so the two do not compare. Rescore the baseline commit and update eval/baseline.json first"
          ]
    | otherwise -> case (summaryOverall summary, baselineOverall b) of
        (Nothing, _) -> GateRefuse ["the summary has no overall agreement, so the two do not compare"]
        (_, Nothing) -> GateRefuse ["the baseline has no overall agreement, so the two do not compare"]
        (Just now, Just was) -> compareScores tolerance was now (baselineCaughtK b) (fst (summaryCaught summary))

-- | The gate on two scores that compare: the baseline's overall agreement,
-- this one's, and the sent-back milestones each caught. It fails when
-- agreement dropped by more than 'toleranceAgreementPoints' percentage
-- points or the caught count fell by 'toleranceFewerCaught' or more.
compareScores :: Tolerance -> Double -> Double -> Int -> Int -> GateOutcome
compareScores tolerance was now caughtWas caughtNow
  | failAgree || failCaught = GateFail why
  | otherwise = GatePass
  where
    dropPoints = fromIntegral (round ((was - now) * 100 * 1e6) :: Integer) / 1e6
    fewer = caughtWas - caughtNow
    failAgree = dropPoints > toleranceAgreementPoints tolerance
    failCaught = fewer >= toleranceFewerCaught tolerance
    why =
      ["agreement per criterion dropped " <> points dropPoints <> " points, beyond the " <> points (toleranceAgreementPoints tolerance) <> " the gate fails beyond" | failAgree]
        <> ["the bot catches " <> showText (abs fewer) <> " fewer sent-back milestones, which the gate fails at " <> showText (toleranceFewerCaught tolerance) | failCaught]
    points d = showText (fromIntegral (round (d * 10) :: Int) / 10 :: Double)

-- | The instruction folders: a change to one needs a fresh score.
instructionDirs :: [Text]
instructionDirs = ["prompts", "knowledge", "criteria", "config"]

-- | The files of the instruction folders that no pass of the model is
-- given: a change to one needs no score.
notInstructions :: [Text]
notInstructions = ["config/test-host.json", "config/board.json", "config/gates.yml"]

-- | The code whose text the model reads: a change to it is a change to an
-- instruction.
agentDir :: Text
agentDir = "src/Dfreview/Agent"

-- | The changed paths that need a fresh score: an instruction file, or a
-- file of the agent's code.
scoreNeededPaths :: [Text] -> [Text]
scoreNeededPaths paths =
  [p | p <- paths, any (`underDir` p) instructionDirs, p `notElem` notInstructions]
    <> [p | p <- paths, agentDir `underDir` p, p /= agentDir]
  where
    -- the folder itself, or a path inside it: not one that only begins
    -- with its name
    underDir d p = p == d || (d <> "/") `T.isPrefixOf` p

-- | Whether a change needs a fresh score of the held-out 20.
needsScore :: [Text] -> Bool
needsScore = not . null . scoreNeededPaths
