-- | STUB
module Dfreview.Evidence.Decide (Checklist, loadChecklist, decide) where

import Dfreview.Config (Root)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Evidence (Completeness, EvidenceMap)
import Dfreview.Types.Milestone (Context)

-- | @criteria/evidence-checklist.json@
data Checklist = Checklist

loadChecklist :: Root -> IO Checklist
loadChecklist = error "stub"

-- | Decide every item of the checklist from what the code checks read and, when there is one, the model's map.
decide :: Checklist -> Context -> [Check] -> Maybe EvidenceMap -> Completeness
decide = error "stub"
