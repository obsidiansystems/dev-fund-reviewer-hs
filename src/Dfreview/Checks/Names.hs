-- | STUB
module Dfreview.Checks.Names (nameChecks) where

import Dfreview.Checks.Input (CheckInput)
import Dfreview.Types.Check (Check)

-- | MS-NAMES: environment variables the README tells users to set are read by the code at the delivered commit.
nameChecks :: CheckInput -> IO [Check]
nameChecks = error "stub"
