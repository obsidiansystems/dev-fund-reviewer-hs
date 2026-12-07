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
  , BaselineInner (..)
  , toleranceGate

    -- * What needs a score
  , instructionDirs
  , notInstructions
  , agentDir
  , scoreNeededPaths
  , needsScore
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.List (sort)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config.Limits (Tolerance (..))
import Dfreview.Eval.Score (Summary (..), Weights (..))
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
  parseJSON = withObject "Baseline" $ \o -> do
    agreement <- o .: "agreement"
    caught <- o .: "caught"
    setAt <- o .: "setAt"
    issues <- o .: "issues"
    weights <- o .: "weights"
    overall <- agreement .:? "overall"
    caughtK <- caught .: "k"
    caughtN <- caught .: "n"
    reference <- o .: "referenceSha256"
    pure
      Baseline
        { baselineSetAt = setAt
        , baselineIssues = issues
        , baselineWeights = weights
        , baselineOverall = overall
        , baselineCaughtK = caughtK
        , baselineCaughtN = caughtN
        , baselineReferenceSha256 = reference
        }

-- | The baseline of a @baseline.json@ whose baseline may be null.
data BaselineInner = BaselineInner
  { baselineFileVersion :: Int
  , baselineFileNote :: Maybe Text
  , baselineFileBaseline :: Maybe Baseline
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BaselineInner where
  toJSON b =
    object
      [ "version" .= baselineFileVersion b
      , "note" .= baselineFileNote b
      , "baseline" .= baselineFileBaseline b
      ]

instance FromJSON BaselineInner where
  parseJSON = withObject "BaselineFile" $ \o -> do
    version <- o .: "version"
    note <- o .:? "note"
    baseline <- o .:? "baseline"
    pure BaselineInner{baselineFileVersion = version, baselineFileNote = note, baselineFileBaseline = baseline}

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
    | weightsAccepted (summaryWeights summary) /= weightsAccepted (baselineWeights b)
        || weightsSentBack (summaryWeights summary) /= weightsSentBack (baselineWeights b) ->
        GateRefuse
          [ "the strata are weighted "
              <> T.pack (show (weightsAccepted (summaryWeights summary)))
              <> " accepted to "
              <> T.pack (show (weightsSentBack (summaryWeights summary)))
              <> " sent back, the baseline "
              <> T.pack (show (weightsAccepted (baselineWeights b)))
              <> " to "
              <> T.pack (show (weightsSentBack (baselineWeights b)))
              <> ", so the two do not compare. Rescore the baseline commit and update eval/baseline.json first"
          ]
    | isNothing (summaryOverall summary) ->
        GateRefuse ["the summary has no overall agreement, so the two do not compare"]
    | isNothing (baselineOverall b) ->
        GateRefuse ["the baseline has no overall agreement, so the two do not compare"]
    | otherwise ->
        let dropPoints = case (baselineOverall b, summaryOverall summary) of
              (Just was, Just now) -> fromIntegral (round ((was - now) * 100 * 1e6) :: Integer) / 1e6
              _ -> 0
            fewer = baselineCaughtK b - fst (summaryCaught summary)
            failAgree = dropPoints > toleranceAgreementPoints tolerance
            failCaught = fewer >= toleranceFewerCaught tolerance
            why =
              ["agreement per criterion dropped " <> points dropPoints <> " points, beyond the " <> points (toleranceAgreementPoints tolerance) <> " the gate fails beyond" | failAgree]
                <> ["the bot catches " <> T.pack (show (abs fewer)) <> " fewer sent-back milestones, which the gate fails at " <> T.pack (show (toleranceFewerCaught tolerance)) | failCaught]
         in if failAgree || failCaught then GateFail why else GatePass
  where
    points d = T.pack (show (fromIntegral (round (d * 10) :: Int) / 10 :: Double))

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
  [ p
  | p <- paths
  , any (\d -> p == d || (d <> "/") `T.isPrefixOf` p) instructionDirs
      && p `notElem` notInstructions
  ]
    <> [p | p <- paths, (agentDir <> "/") `T.isPrefixOf` p]

-- | Whether a change needs a fresh score of the held-out 20.
needsScore :: [Text] -> Bool
needsScore paths = not (null (scoreNeededPaths paths))
