-- | The recorded logs of real test runs, each with the counts that its
-- summary lines state, and the lines that say a test skipped its work or
-- that a Gradle test failed, or that start a cargo test's output.
--
-- @test\/fixtures\/output\/cases.json@ holds one object for each log: its
-- name, the log, and the counts, or @null@ when the log states no summary
-- that a reader knows. This module reads the file and checks every case.
module Dfreview.Sandbox.Output.CountsSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict', withObject, (.!=), (.:), (.:?))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Output.Counts (saysSkipped, testCounts)
import Dfreview.Sandbox.Output.Counts.Cargo (outputTest)
import Dfreview.Sandbox.Output.Counts.Jvm (failedGradleTest)
import Dfreview.Types.Check (TestCounts (..))
import Test.Hspec

-- | One recorded log and the counts its summary lines state.
data Case = Case
  { caseName :: Text
  , caseLog :: Text
  , caseCounts :: Maybe Counts
  }

-- | The counts as the file writes them.
data Counts = Counts
  { countsPassed :: Int
  , countsFailed :: Int
  , countsSkipped :: Int
  , countsPrintedSkip :: Int
  }

instance FromJSON Case where
  parseJSON = withObject "case" $ \o ->
    Case <$> o .: "name" <*> o .: "log" <*> o .:? "counts"

instance FromJSON Counts where
  parseJSON = withObject "counts" $ \o ->
    Counts
      <$> o .: "passed"
      <*> o .: "failed"
      <*> o .: "skipped"
      <*> o .:? "printedSkip" .!= 0

-- | The expected counts in the type that the reader returns.
testCountsOf :: Counts -> TestCounts
testCountsOf c =
  TestCounts
    { testsPassed = countsPassed c
    , testsFailed = countsFailed c
    , testsSkipped = countsSkipped c
    , testsPrintedSkip = countsPrintedSkip c
    }

spec :: Spec
spec = do
  describe "testCounts" $ do
    recorded <- runIO (eitherDecodeFileStrict' "test/fixtures/output/cases.json" :: IO (Either String [Case]))
    case recorded of
      Left err -> it "reads the recorded cases" $ expectationFailure err
      Right cases ->
        forM_ cases $ \c ->
          it (T.unpack (caseName c)) $
            testCounts (caseLog c) `shouldBe` fmap testCountsOf (caseCounts c)
  describe "saysSkipped" $ do
    it "reads a sentence that says that the test skipped its work" $
      saysSkipped "skipping the live suite" `shouldBe` True
    it "does not read a count of skipped tests" $
      saysSkipped "3 skipped" `shouldBe` False
    it "does not read a count that said that nothing was skipped" $
      saysSkipped "skipped: 0" `shouldBe` False
    it "does not read an identifier that begins with skip" $
      saysSkipped "skip_serializing" `shouldBe` False
    it "reads a test's logged line without the place that go test put before it" $
      saysSkipped "main_test.go:12: skipping: no ledger is reachable" `shouldBe` True
  describe "outputTest" $
    it "names the test in the line that starts its output, also a test in the docs, whose name holds blanks, and none in the line that starts what it wrote to stderr or in the line of its result" $
      map outputTest ["---- tests::submits stdout ----", "---- src/lib.rs - pay (line 12) stdout ----", "---- tests::submits stderr ----", "test tests::submits ... FAILED"]
        `shouldBe` [Just "tests::submits", Just "src/lib.rs - pay (line 12)", Nothing, Nothing]
  describe "failedGradleTest" $
    it "names the test in the line of a failed one, and none in that of a test that passed or in what a test printed" $
      map failedGradleTest ["LedgerTest > submits() FAILED", "LedgerTest > adds() PASSED", "    ledger > submit FAILED"]
        `shouldBe` [Just "LedgerTest > submits()", Nothing, Nothing]
