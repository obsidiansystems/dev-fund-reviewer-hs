-- | A whole review in one process, on one machine: every job of the review
-- workflow in order, on one run folder, with nothing written to GitHub.
--
-- This is how a person tries the bot on an issue, and how the eval runs it
-- on a past milestone. The jobs are the same functions the workflow runs.
module Dfreview.Job.Review
  ( reviewChain
  ) where

import Control.Monad (unless, void, when)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Job.Assess (assessJob)
import Dfreview.Job.Env (Env (..), newEnv)
import Dfreview.Job.Evidence (evidenceJob)
import Dfreview.Job.Investigate (investigateJob)
import Dfreview.Job.Manifest (manifestJob)
import Dfreview.Job.Publish (publishDryRun)
import Dfreview.Job.Sandbox (sandboxJob)
import Dfreview.Job.Start (StartOptions, startJob)
import Dfreview.Job.StaticAnalysis (staticAnalysisJob)
import Dfreview.Job.Verify (verifyJob)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Writes (StartArtifact (..))
import System.FilePath ((</>))

-- | Run the jobs of one review in the run folder. With the test
-- environment switched on, the builds and tests run on this machine and
-- their result is used unsigned, which only a run outside GitHub Actions
-- may do.
--
-- The order is the workflow's: when the evidence falls short the review
-- goes from the evidence check straight to verify, and a run of the daily
-- pass that finds the report unchanged ends after the checks.
reviewChain :: FilePath -> Bool -> StartOptions -> IO ()
reviewChain dir withTestEnvironment options = do
  env <- newEnv dir mempty
  start <- startJob env options
  if not (startGo start)
    then TIO.putStrLn ("The review does not start: " <> startReason start)
    else do
      checks <- staticAnalysisJob env
      unless (checksUnchanged checks) $ do
        evidence <- evidenceJob env
        unless (evidenceStop evidence) $ do
          void (investigateJob env)
          when withTestEnvironment (void (sandboxJob env Nothing))
          void (assessJob env allowUnsigned)
        void (verifyJob env allowUnsigned)
        void (publishDryRun env)
        TIO.putStrLn ("The comment is in " <> T.pack (envDir env </> "final.md"))
      void (manifestJob env)
  where
    allowUnsigned = True
