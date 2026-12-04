-- | STUB
module Dfreview.Checks.Attestations (attestationChecks) where

import Dfreview.Checks.Input (CheckInput)
import Dfreview.Types.Check (Check)

-- | AT-ATTEST and AT-TRACE: a linked third-party attestation was posted by the account the report names; a posted test log names a delivered commit and tests that commit defines.
attestationChecks :: CheckInput -> IO [Check]
attestationChecks = error "stub"
