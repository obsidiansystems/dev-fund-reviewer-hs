-- | STUB
module Dfreview.Verify.Claims (verifyClaim) where

import Data.Text (Text)
import Dfreview.Types.Claim (ClaimInput, VerifiedClaim)
import Dfreview.Verify.Sources (Facts, Sources)

-- | Open the location a claim names and say what is there, or why the claim is refused.
verifyClaim :: Sources -> Facts -> ClaimInput -> IO (Either Text VerifiedClaim)
verifyClaim = error "stub"
