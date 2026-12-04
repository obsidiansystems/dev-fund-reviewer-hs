-- | STUB
module Dfreview.Checks.Versions (versionChecks) where

import Dfreview.Checks.Input (CheckInput)
import Dfreview.Types.Check (Check)

-- | MS-VERSION: package versions the report claims were published by the day of the report.
versionChecks :: CheckInput -> IO [Check]
versionChecks = error "stub"
