-- | How long a phase of a run may take, and which runs of the delivery run
-- once more on LocalNet.
module Dfreview.Sandbox.Session.RunSpec (spec) where

import Data.Time (addUTCTime, getCurrentTime)
import Dfreview.Host.QueueSpec (run)
import Dfreview.Sandbox.Docker (Phase (..))
import Dfreview.Sandbox.Session.Run (Open (..), phaseSeconds, rerunOf)
import Dfreview.Sandbox.SessionSpec (planned, sessionIn, standIn)
import Dfreview.Types.Sandbox (PlannedRun (..), Rerun (..), RunRecord (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Session.Run" $ do
  describe "phaseSeconds" $
    it "gives a phase the fifteen minutes of a step, or only what the session has left, and says why it does not start once nothing is left" $ do
      (commands, _) <- standIn []
      config <- sessionIn "/s"
      now <- getCurrentTime
      let ending seconds = Open{openConfig = config, openCommands = commands, openRuntime = "runsc", openWork = "/s/w", openNumber = 4, openProxyUrl = "", openProxyLog = "/s/w/proxy-log", openEnd = addUTCTime seconds now, openCpuBefore = Nothing}
      phaseSeconds (ending 3600) Fetch `shouldReturn` Right 900
      fmap (<= 600) <$> phaseSeconds (ending 600) Fetch `shouldReturn` Right True
      mapM (phaseSeconds (ending 0)) [Fetch, Test]
        `shouldReturn` [Left "time limit: the review's run window ended before the run could start", Left "the review's run window ended before its command could run"]

  describe "rerunOf" $
    it "reruns a run of the delivery whose tests needed a node, on the version its plan names or skipped for the plan's reason, but no requested run and none whose tests needed Docker" $ do
      let own = (planned "repo-1" Nothing){plannedRerun = Just (RerunOn "0.9.3")}
          needed what = (run Nothing){recordDetail = "the project's own tests need " <> what <> ", which the test environment does not provide: connection refused"}
          unpinned = "the bot pins no images and compose tree for LocalNet 0.7.0"
          why = "a rerun of repo-1, whose tests needed a running Canton node"
      map (`rerunOf` needed "a running Canton node") [own, own{plannedRerun = Just (NoRerun unpinned)}, own{plannedRerun = Nothing}]
        `shouldBe` [ Just (planned "repo-1-localnet" (Just "0.9.3"), why)
                   , Just ((planned "repo-1-localnet" Nothing){plannedSkip = Just unpinned}, why)
                   , Nothing
                   ]
      rerunOf own (needed "Docker") `shouldBe` Nothing
