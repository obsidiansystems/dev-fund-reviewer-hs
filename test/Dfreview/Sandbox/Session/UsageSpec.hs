-- | What a session has used, and the limit it reaches.
module Dfreview.Sandbox.Session.UsageSpec (spec) where

import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Dfreview.Config (Root (..))
import Dfreview.Config.Limits (Limits (..), TestLimits (..), loadLimits)
import Dfreview.Process (cmd)
import Dfreview.Sandbox.Docker (Commands (..))
import Dfreview.Sandbox.Session.Usage (cpuUsage, diskUsage, diskUsed, limitReached, sliceCpu)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Session.Usage" $ do
  let host printed = Commands{commandsDocker = \_ _ _ _ _ -> pure (Nothing, False), commandsOutput = \command -> pure (lookup command printed)}

  describe "cpuUsage" $ do
    it "reads the CPU time of a cgroup from the kernel's cpu.stat" $
      cpuUsage (T.unlines ["usage_usec 6176114323", "user_usec 5261734112", "system_usec 914380211", "nr_periods 0", "nr_throttled 0", "throttled_usec 0"])
        `shouldBe` Just 6176114323

    it "reads none from a text that ends before the number, or that has no whole number in its place" $
      mapMaybe cpuUsage ["", "usage_us", "usage_usec", "usage_usec -\nuser_usec 5261734112", "usage_usec 61761x4323", "user_usec 5261734112"]
        `shouldBe` []

  describe "sliceCpu" $
    it "reads the cpu.stat of dfreview.slice, and gives none when the host does not show it" $ do
      sliceCpu (host [(cmd "cat" ["/sys/fs/cgroup/dfreview.slice/cpu.stat"], "usage_usec 6176114323\nuser_usec 5261734112")]) `shouldReturn` Just 6176114323
      sliceCpu (host []) `shouldReturn` Nothing

  describe "limitReached" $
    it "names the limit that is used up, the one on CPU time before the one on downloads, and none for CPU time that cannot be read" $ do
      limits <- limitsTestEnvironment <$> loadLimits (Root ".")
      let reached = limitReached limits{testCpuMinutes = 240, testDownloadGiB = 15}
          cpuTime = Just "the test environment's limit of 240 minutes of CPU time for one review was reached"
          downloads = Just "the test environment's limit of 15 GiB of downloads for one review was reached"
      reached (Just 14_399_999_999) 16_106_127_359 `shouldBe` Nothing
      reached (Just 14_400_000_000) 0 `shouldBe` cpuTime
      reached (Just 14_400_000_000) 16_106_127_360 `shouldBe` cpuTime
      reached (Just 0) 16_106_127_360 `shouldBe` downloads
      reached Nothing 16_106_127_360 `shouldBe` downloads
      reached Nothing 0 `shouldBe` Nothing

  describe "diskUsage" $
    it "reads how full a disk is from what df prints, and nothing where df prints no number" $ do
      diskUsage "Use%\n 100%" `shouldBe` Just 100
      diskUsage "Use%\n   7%" `shouldBe` Just 7
      mapMaybe diskUsage ["", "Use%", "Use%\n   -", "Use%\n  1x%", "Use%\n 100"] `shouldBe` []

  describe "diskUsed" $
    it "asks df about the disk that the folder is on, and gives none when df fails or prints no number" $ do
      let df printed = host [(cmd "df" ["--output=pcent", "/w/a1"], printed)]
      mapM (`diskUsed` "/w/a1") [df "Use%\n 100%", df "Use%\n   -", host []] `shouldReturn` [Just 100, Nothing, Nothing]
