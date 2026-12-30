-- | How long a phase of a run may take, and which runs of the delivery run
-- once more, on LocalNet or without the packages that did not build.
module Dfreview.Sandbox.Session.RunSpec (spec) where

import Control.Monad ((>=>))
import Data.Time (addUTCTime, getCurrentTime)
import Dfreview.Host.QueueSpec (run)
import Dfreview.Sandbox.Docker (Phase (..))
import Dfreview.Sandbox.Session.Run (Open (..), phaseSeconds, rerunOf, restOf)
import Dfreview.Sandbox.SessionSpec (cargoStopped, planned, sessionIn, standIn)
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

  describe "restOf" $ do
    let own = (planned "repo-1" Nothing){plannedMembers = ["acme-cli", "acme-core", "acme-ledger", "acme-wallet"]}
        without name stopped = fst <$> restOf stopped (cargoStopped name)

    it "tests a workspace once more without the packages whose build script failed or that did not compile, also when cargo colours its words, and names each of them once" $
      restOf own ("\ESC[1m\ESC[91merror\ESC[0m: failed to run custom build command for `acme-core v0.1.0 (/w/src/core)`\n" <> cargoStopped "acme-cli" <> cargoStopped "acme-cli")
        `shouldBe` Just
          ( own
              { plannedId = "repo-1-rest"
              , plannedRepo = "example/repo (without acme-core and acme-cli, which did not build)"
              , plannedCommand = "cargo test --workspace --exclude acme-core --exclude acme-cli"
              , plannedTest = "cargo test --workspace --exclude acme-core --exclude acme-cli --offline -- --show-output"
              , plannedMembers = ["acme-ledger", "acme-wallet"]
              }
          , "a rerun of repo-1, whose build stopped at acme-core and acme-cli"
          )

    it "leaves out a second package when that stops the rerun, but no third, and gives no other rerun when cargo stops at the same package again" $ do
      let both = (without "acme-cli" >=> without "acme-core") own
      fmap plannedRepo both `shouldBe` Just "example/repo (without acme-cli, which did not build) (without acme-core, which did not build)"
      fmap plannedCommand both `shouldBe` Just "cargo test --workspace --exclude acme-core --exclude acme-cli"
      map ($ own) [without "acme-cli" >=> without "acme-core" >=> without "acme-ledger", without "acme-cli" >=> without "acme-cli"]
        `shouldBe` [Nothing, Nothing]

    it "keeps the --all-features of the run's commands" $ do
      let rest = without "acme-cli" own{plannedCommand = "cargo test --all-features", plannedTest = "cargo test --offline --workspace --all-features -- --show-output"}
      map (<$> rest) [plannedCommand, plannedTest]
        `shouldBe` [Just "cargo test --workspace --exclude acme-cli --all-features", Just "cargo test --workspace --exclude acme-cli --offline --all-features -- --show-output"]

    it "gives no rerun when cargo named no package or also one that is not of the workspace, and when no other package is left" $
      [ restOf own{plannedMembers = members} logged
      | (members, logged) <-
          [ (["acme-cli", "acme-core"], "error: no matching package named `serde` found\n")
          , (["acme-cli", "acme-core"], cargoStopped "acme-cli" <> cargoStopped "serde")
          , (["acme-cli"], cargoStopped "acme-cli")
          ]
      ]
        `shouldBe` replicate 3 Nothing
