-- | STUB
module Dfreview.Checks.Links (linkChecks) where

import Dfreview.Checks.Input (CheckInput)
import Dfreview.Types.Check (Check)

-- | MS-EVIDENCE: every link of the report opens; links into a delivered repository are looked up in the delivered commit; a cited pull request was merged.
linkChecks :: CheckInput -> IO [Check]
linkChecks = error "stub"
