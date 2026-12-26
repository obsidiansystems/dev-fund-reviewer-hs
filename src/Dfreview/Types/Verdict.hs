-- | What the review says of each criterion.
module Dfreview.Types.Verdict
  ( Verdict (..)
  , verdictLabel
  , notRefuted
  , notReached
  , Refutation (..)
  , ItemVerdict (..)
  , Assessment (..)
  , verdictCounts
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Text (Text)
import Dfreview.Json (enumOptions, recordOptions)
import Dfreview.Types.Claim (VerifiedClaim)
import GHC.Generics (Generic)

data Verdict
  = Met
  | Partly
  | NotMet
  | CannotVerify
  | -- | No verdict: the criterion needs a person's quality call, and the
    -- review says what it checked and found.
    HeadsUp
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Verdict where toJSON = genericToJSON (enumOptions "" '_')
instance FromJSON Verdict where parseJSON = genericParseJSON (enumOptions "" '_')

-- | The verdict as the comment writes it.
verdictLabel :: Verdict -> Text
verdictLabel = \case
  Met -> "Met"
  Partly -> "Partly met"
  NotMet -> "Not met"
  CannotVerify -> "Can't verify"
  HeadsUp -> "Heads-up"

-- | The name of the not-refuted reason: a verdict the refute pass did not check.
notRefuted :: Text
notRefuted = "The second pass did not check the first verdict."

-- | The name of the not-reached reason: a criterion no pass gave a verdict.
notReached :: Text
notReached = "The review did not reach this criterion."

-- | What the second pass, which tries to disprove each verdict, did with it.
data Refutation
  = -- | It tried to break the verdict and the verdict stands.
    Confirmed
  | -- | It replaced the verdict; the text says what broke the old one.
    Revised Text
  deriving stock (Eq, Show, Generic)

instance ToJSON Refutation
instance FromJSON Refutation

data ItemVerdict = ItemVerdict
  { verdictItem :: Text
  -- ^ The criterion's id.
  , verdictVerdict :: Verdict
  , verdictReason :: Text
  -- ^ One plain sentence. For a heads-up: what was found.
  , verdictChecked :: Maybe Text
  -- ^ For a heads-up: what the review looked at.
  , verdictClaims :: [Text]
  -- ^ The ids of the claims the verdict rests on.
  , verdictRefutation :: Maybe Refutation
  -- ^ 'Nothing' until the second pass has looked at it. A verdict the
  -- second pass never reached is posted as Can't verify.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ItemVerdict where toJSON = genericToJSON (recordOptions "verdict")
instance FromJSON ItemVerdict where parseJSON = genericParseJSON (recordOptions "verdict")

-- | The outcome of the model passes.
data Assessment = Assessment
  { assessmentVerdicts :: [ItemVerdict]
  , assessmentClaims :: [VerifiedClaim]
  -- ^ Every claim a verdict cites.
  , assessmentModel :: Text
  , assessmentStopped :: Maybe Text
  -- ^ Why the passes ended early, if they did: a cost, time or turn limit.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Assessment where toJSON = genericToJSON (recordOptions "assessment")
instance FromJSON Assessment where parseJSON = genericParseJSON (recordOptions "assessment")

-- | How many criteria got each verdict. The report shows these counts and
-- no overall label.
verdictCounts :: [ItemVerdict] -> [(Verdict, Int)]
verdictCounts verdicts =
  [(v, length (filter ((== v) . verdictVerdict) verdicts)) | v <- [minBound .. maxBound]]
