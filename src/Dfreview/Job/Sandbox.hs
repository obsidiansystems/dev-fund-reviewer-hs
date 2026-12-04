-- | STUB
module Dfreview.Job.Sandbox (planOf, sandboxJob) where

import Data.ByteString (ByteString)
import Dfreview.Job.Env (Env)
import Dfreview.Types.Artifacts (ChecksArtifact, StartArtifact)
import Dfreview.Types.Sandbox (Plan, QueuedRun, Signed)

-- | What a review asks the test host to run.
planOf :: StartArtifact -> ChecksArtifact -> [QueuedRun] -> Plan
planOf = error "stub"

-- | Run the plan of a run folder in the test environment and write @sandbox.json@, signed when given the host's secret key.
sandboxJob :: Env -> Maybe ByteString -> IO Signed
sandboxJob = error "stub"
