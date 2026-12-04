-- | The manifest's pure decisions: the digest of a folder's files and the
-- word the monthly counts give a run.
module Dfreview.Job.ManifestSpec (spec) where

import Data.ByteString (ByteString)
import Dfreview.Job.Manifest
import Test.Hspec

files :: [(FilePath, ByteString)]
files = [("prompts/one.md", "one"), ("prompts/two.md", "two"), ("config/board.json", "{}")]

spec :: Spec
spec = do
  describe "digestOfFiles" $ do
    it "does not depend on the order the files are listed in" $
      digestOfFiles files `shouldBe` digestOfFiles (reverse files)

    it "changes when a file is renamed" $
      digestOfFiles files `shouldNotBe` digestOfFiles (("prompts/renamed.md", "one") : drop 1 files)

  describe "manifestOutcomeOf" $ do
    let facts =
          ManifestFacts
            { factsStarted = True
            , factsMeasured = False
            , factsUnchanged = False
            , factsEvidenceStopped = False
            , factsReviewed = False
            }

    it "says a run whose start did not go on did not start" $
      manifestOutcomeOf (facts {factsStarted = False}) `shouldBe` "not-started"

    it "says a measurement is a measurement" $
      manifestOutcomeOf (facts {factsMeasured = True}) `shouldBe` "measurement"

    it "says an unchanged report is unchanged" $
      manifestOutcomeOf (facts {factsUnchanged = True}) `shouldBe` "unchanged"

    it "says an evidence stop is evidence-incomplete" $
      manifestOutcomeOf (facts {factsEvidenceStopped = True}) `shouldBe` "evidence-incomplete"

    it "says a posted assessment is review-posted" $
      manifestOutcomeOf (facts {factsReviewed = True}) `shouldBe` "review-posted"

    it "says anything else could not finish" $
      manifestOutcomeOf facts `shouldBe` "could-not-finish"
