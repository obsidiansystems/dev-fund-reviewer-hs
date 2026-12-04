-- | STUB
module Dfreview.Checks.Files (fileChecks) where

import Dfreview.Checks.Input (CheckInput)
import Dfreview.Types.Check (Check)

-- | MS-FILES, MS-LICENSE and MS-CI: the paths the report names, a license file and the project's own CI, at each delivered commit.
fileChecks :: CheckInput -> IO [Check]
fileChecks = error "stub"
