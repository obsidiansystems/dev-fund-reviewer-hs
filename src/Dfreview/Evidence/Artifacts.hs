-- | STUB
module Dfreview.Evidence.Artifacts (judgeMapping) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Claim (VerifiedClaim)
import Dfreview.Types.Evidence (Mapping)
import Dfreview.Types.Milestone (Context)

-- | Whether the lines a mapping cites hold what its status says, or why the mapping is refused.
judgeMapping :: Context -> [Check] -> Map Text VerifiedClaim -> Mapping -> Either Text ()
judgeMapping = error "stub"
