-- | Tests of reading the project's own CI at a delivered commit.
module Dfreview.Checks.CiSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Dfreview.Checks.Ci (CheckRun (..), CheckRuns (..), decideCi)
import Dfreview.Types.Check (Check (..))
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldSatisfy)

spec :: Spec
spec =
  describe "decideCi" $
    it "names eight of the completed runs and says how many more there are" $
      checkDetail (decideCi Map.empty sdk (CheckRuns [run ("job " <> T.pack (show n)) "success" | n <- [1 .. 10 :: Int]]))
        `shouldSatisfy` T.isSuffixOf "job 7 (success) and job 8 (success) and 2 more."
  where
    sdk = Target{targetRepo = "acme/sdk", targetSha = "0123456789abcdef", targetHow = "release v1.0.0 named in the delivery report", targetGuessed = False, targetBeforeReport = True}
    run name conclusion = CheckRun{ciRunName = name, ciRunConclusion = Just conclusion}
