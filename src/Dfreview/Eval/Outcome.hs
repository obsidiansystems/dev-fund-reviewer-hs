-- | What the bot said about one criterion, reduced to an outcome, and
-- which outcomes agree with a grader's answer. The outcome names are
-- those the sheets and the summary write. 'acceptable' gives the outcomes
-- step 1 accepts for a criterion, and 'agrees' tests one against them.
module Dfreview.Eval.Outcome
  ( -- * What the bot said
    Outcome (..)
  , outcomeName
  , botOutcome
  , verdictOutcome
  , verdictFor

    -- * What agrees
  , Acceptable (..)
  , acceptable
  , graderVerdict
  , acceptedOutcomes
  , agrees
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.List (find)
import Data.Text (Text)
import Dfreview.Eval.Sheet (GraderVerdict (..), SheetCriterion (..))
import Dfreview.Json (enumOptions, enumWord)
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..))
import GHC.Generics (Generic)

-- | What the bot said about a criterion: a verdict, a heads-up, or nothing.
data Outcome = OutcomeMet | OutcomePartly | OutcomeNotMet | OutcomeCannotVerify | OutcomeHeadsUp | OutcomeMissing
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Outcome where toJSON = genericToJSON (enumOptions "Outcome" '_')
instance FromJSON Outcome where parseJSON = genericParseJSON (enumOptions "Outcome" '_')

-- | The outcome's name, as the sheets and the summary write it.
outcomeName :: Outcome -> Text
outcomeName = enumWord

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
    , acceptableVerdict = if qualityCall then Nothing else graderVerdict =<< sheetCriterionVerdict c
    }
  where
    qualityCall = sheetCriterionQualityCall c == Just True

-- | The bot's verdict that matches a grader's. A grader's Can't verify is
-- no verdict the bot can match: what agrees then is 'acceptableCannotVerify'.
graderVerdict :: GraderVerdict -> Maybe Verdict
graderVerdict = \case
  GraderMet -> Just Met
  GraderPartly -> Just Partly
  GraderNotMet -> Just NotMet
  GraderCannotVerify -> Nothing

-- | The outcomes step 1 accepts, in the order the summary writes them: a
-- heads-up, Can't verify, then the grader's verdict. 'acceptable' gives
-- only Met, Partly met or Not met as that verdict, so the list holds each
-- outcome once, and never 'OutcomeMissing'.
acceptedOutcomes :: Acceptable -> [Outcome]
acceptedOutcomes ok =
  [OutcomeHeadsUp | acceptableHeadsUp ok]
    <> [OutcomeCannotVerify | acceptableCannotVerify ok]
    <> [verdictOutcome v | Just v <- [acceptableVerdict ok]]

-- | Whether the bot's outcome is one step 1 accepts.
agrees :: Acceptable -> Outcome -> Bool
agrees ok outcome = outcome `elem` acceptedOutcomes ok
