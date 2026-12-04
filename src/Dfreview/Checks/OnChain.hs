-- | STUB
module Dfreview.Checks.OnChain (onChainChecks) where

import Dfreview.Checks.Input (CheckInput)
import Dfreview.Types.Check (Check)

-- | MS-ONCHAIN: update IDs the report cites exist on the configured Scan.
onChainChecks :: CheckInput -> IO [Check]
onChainChecks = error "stub"
