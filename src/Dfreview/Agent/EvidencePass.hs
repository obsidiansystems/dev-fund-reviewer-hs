-- | STUB
module Dfreview.Agent.EvidencePass (runEvidencePass) where

import Dfreview.Agent.Loop (Budget, Model)
import Dfreview.Config (Limits, Root)
import Dfreview.Types.Artifacts (PassCost)
import Dfreview.Types.Evidence (EvidenceMap)
import Dfreview.Verify.Sources (Facts, Sources)

-- | The model pass of the evidence check: for each criterion, where the report gives its evidence.
runEvidencePass :: Root -> Limits -> Model -> Budget -> Sources -> Facts -> IO (EvidenceMap, PassCost)
runEvidencePass = error "stub"
