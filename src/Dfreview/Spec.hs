-- | STUB
module Dfreview.Spec (loadSpec) where

import Data.Time (UTCTime)
import Dfreview.GitHub (GitHub, Issue)
import Dfreview.Types.Milestone (Spec)

-- | The milestone's criteria, read from the approved proposal the issue names, or else from the issue body.
-- With a cutoff, the proposal is read as it was then.
loadSpec :: GitHub -> Maybe UTCTime -> Issue -> IO Spec
loadSpec = error "stub"
