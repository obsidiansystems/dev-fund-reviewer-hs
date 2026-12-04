-- | The slice that caps all runs: its unit, and the reading of the limits
-- systemd reports.
module Dfreview.Host.Admin.SliceSpec (spec) where

import Data.Text qualified as T
import Dfreview.Host.Admin.Slice
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Host.Admin.Slice" $ do
  it "writes the limits into the unit" $ do
    let unit = T.lines (sliceUnit wantedLimits)
    unit `shouldSatisfy` elem "CPUQuota=1200%"
    unit `shouldSatisfy` elem "MemoryMax=40G"
    unit `shouldSatisfy` elem "TasksMax=20000"

  describe "timeSpan" $ do
    it "reads systemd's time spans as seconds" $ do
      timeSpan "12s" `shouldBe` Limited 12
      timeSpan "500ms" `shouldBe` Limited 0.5
      timeSpan "1min 30s" `shouldBe` Limited 90

    it "reads infinity as no limit" $
      timeSpan "infinity" `shouldBe` Unlimited

    it "does not guess at what it cannot read" $ do
      timeSpan "" `shouldBe` Unreadable
      timeSpan "12 parsecs" `shouldBe` Unreadable

  describe "sliceReport" $ do
    let showOutput cpu memory tasks = T.unlines ["CPUQuotaPerSecUSec=" <> cpu, "MemoryMax=" <> memory, "TasksMax=" <> tasks]
        judged cpu memory tasks = sliceReport wantedLimits (parseSliceState (showOutput cpu memory tasks))

    it "accepts the limits the setup writes" $
      judged "12s" "42949672960" "20000" `shouldBe` (True, "12 CPUs, 40G, 20000 tasks (each must be set, at most 12 CPUs, 40G and 20000 tasks)")

    it "accepts lower limits, for a smaller host" $
      fst (judged "4s" "8589934592" "5000") `shouldBe` True

    it "rejects a looser limit" $
      fst (judged "16s" "42949672960" "20000") `shouldBe` False

    it "rejects a limit that is not set" $ do
      let (ok, text) = judged "12s" "infinity" "20000"
      ok `shouldBe` False
      text `shouldSatisfy` T.isInfixOf "no memory limit"

    it "rejects output that lacks a property" $
      fst (sliceReport wantedLimits (parseSliceState "MemoryMax=42949672960\n")) `shouldBe` False
