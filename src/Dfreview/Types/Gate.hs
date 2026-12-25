-- | The result of a committee gate. Gates report; they never stop a review.
module Dfreview.Types.Gate
  ( Level (..)
  , levelWord
  , GateLink (..)
  , GateResult (..)
  , unknownGate
  , gatesNotRun
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Text (Text)
import Dfreview.Json (enumOptions, recordOptions)
import GHC.Generics (Generic)

data Level
  = GatePass
  | -- | Something a reviewer should look at.
    GateFlag
  | -- | The bot could not tell: a read failed, or the facts are not there.
    GateUnknown
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Level where toJSON = genericToJSON (enumOptions "Gate" '-')
instance FromJSON Level where parseJSON = genericParseJSON (enumOptions "Gate" '-')

-- | The level as the comment writes it.
levelWord :: Level -> Text
levelWord = \case
  GatePass -> "Pass"
  GateFlag -> "Flag"
  GateUnknown -> "Unknown"

data GateLink = GateLink
  { gateLinkUrl :: Text
  , gateLinkLabel :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON GateLink where toJSON = genericToJSON (recordOptions "gateLink")
instance FromJSON GateLink where parseJSON = genericParseJSON (recordOptions "gateLink")

data GateResult = GateResult
  { gateId :: Text
  , gateTitle :: Text
  , gateLevel :: Level
  , gateSummary :: Text
  -- ^ Plain sentences: what the gate found.
  , gateLinks :: [GateLink]
  -- ^ What the gate read to decide.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON GateResult where toJSON = genericToJSON (recordOptions "gate")
instance FromJSON GateResult where parseJSON = genericParseJSON (recordOptions "gate")

-- | The result of a gate that could not run, with why.
unknownGate :: Text -> Text -> Text -> GateResult
unknownGate ident title why =
  GateResult{gateId = ident, gateTitle = title, gateLevel = GateUnknown, gateSummary = why, gateLinks = []}

-- | Why a measurement with a cutoff has no gate.
gatesNotRun :: Text
gatesNotRun = "The gates are not run for a measurement with a cutoff, since they read the issue as it is now."
