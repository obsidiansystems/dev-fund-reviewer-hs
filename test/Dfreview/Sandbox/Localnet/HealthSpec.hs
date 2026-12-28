-- | What the record of a run says once LocalNet was read after it.
module Dfreview.Sandbox.Localnet.HealthSpec (spec) where

import Dfreview.Host.QueueSpec (run)
import Dfreview.Process (Cmd (..))
import Dfreview.Sandbox.Docker (Commands (..))
import Dfreview.Sandbox.Localnet.Health (afterRun)
import Dfreview.Sandbox.LocalnetSpec (config)
import Dfreview.Sandbox.SessionSpec (cantonWas)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (Network (..), RunRecord (..))
import Test.Hspec

spec :: Spec
spec = describe "afterRun" $
  it "leaves a run that failed on LocalNet unverified when canton was down after it or Docker did not answer, and any other record as it is" $ do
    let host states = Commands{commandsDocker = \_ _ _ _ _ -> pure (Nothing, False), commandsOutput = \command -> pure (if "ps" `elem` cmdArgs command then Just "3f2a1b0c9d8e" else states)}
        failed = (run Nothing){recordStatus = Fail, recordNetwork = Localnet}
        unverified why = failed{recordStatus = Unverified, recordDetail = "LocalNet 0.9.3 " <> why <> ", so the run's result does not count: it ended"}
        others = [failed{recordStatus = Pass}, failed{recordNetwork = Offline}]
    mapM (\states -> afterRun (host states) config failed) [Just (cantonWas "running false"), Just (cantonWas "exited false"), Nothing]
      `shouldReturn` [failed, unverified "was down after the run: canton exited", unverified "could not be read after the run: Docker did not answer"]
    mapM (afterRun (host Nothing) config) others `shouldReturn` others
