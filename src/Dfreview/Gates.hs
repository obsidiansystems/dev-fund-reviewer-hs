-- | STUB
module Dfreview.Gates (GateEnv (..), runGates) where

import Data.Text (Text)
import Dfreview.Config (Root)
import Dfreview.GitHub (Comment, GitHub, Issue)
import Dfreview.Types.Gate (GateResult)
import Dfreview.Types.Milestone (ReportComment, Spec)
import Dfreview.Types.People (People)

data GateEnv = GateEnv
  { gateRoot :: Root
  , gateGitHub :: GitHub
  , gateIssue :: Issue
  , gateComments :: [Comment]
  , gateSpec :: Spec
  , gateDelivery :: [ReportComment]
  , gateChampions :: [Text]
  , gateGrantees :: [Text]
  , gatePeople :: People
  }

-- | Run every gate of @config/gates.yml@, in its order. A gate never throws: what it cannot read gives unknown.
runGates :: GateEnv -> IO [GateResult]
runGates = error "stub"
