-- | The manifest's pure decisions: the digest of a folder's files, the word
-- the monthly counts give a run and the model that the manifest names.
module Dfreview.Job.ManifestSpec (spec) where

import Data.ByteString (ByteString)
import Dfreview.Job.Manifest
import Dfreview.Post.InputSpec (goneOn, noAssessment)
import Dfreview.Types.Artifacts (AssessArtifact (..), EvidenceArtifact (..))
import Dfreview.Types.Verdict (Assessment (..))
import Dfreview.Types.Writes (PublishRecord (..), reviewWrite, writeLine)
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
            , factsPosted = True
            }

    it "says a run whose start did not go on did not start" $
      manifestOutcomeOf (facts{factsStarted = False}) `shouldBe` "not-started"

    it "says a measurement is a measurement" $
      manifestOutcomeOf (facts{factsMeasured = True}) `shouldBe` "measurement"

    it "says an unchanged report is unchanged" $
      manifestOutcomeOf (facts{factsUnchanged = True}) `shouldBe` "unchanged"

    it "says an evidence stop is evidence-incomplete" $
      manifestOutcomeOf (facts{factsEvidenceStopped = True}) `shouldBe` "evidence-incomplete"

    it "says a posted assessment is review-posted" $
      manifestOutcomeOf (facts{factsReviewed = True}) `shouldBe` "review-posted"

    it "says an assessment the writer refused or could not post could not finish" $
      manifestOutcomeOf (facts{factsReviewed = True, factsPosted = False}) `shouldBe` "could-not-finish"

    it "says anything else could not finish" $
      manifestOutcomeOf facts `shouldBe` "could-not-finish"

  describe "modelUsed" $
    it "names the model that judged, else the one that was asked for the evidence, else none" $ do
      let judged = Assessment{assessmentVerdicts = [], assessmentClaims = [], assessmentModel = "the model that judged", assessmentStopped = Nothing}
          assesses = [Nothing, Just noAssessment, Just noAssessment{assessAssessment = Just judged}]
      [modelUsed evidence assess | evidence <- [Nothing, Just goneOn{evidenceModel = Nothing}, Just goneOn], assess <- assesses]
        `shouldBe` [Nothing, Nothing, Just "the model that judged", Nothing, Nothing, Just "the model that judged", Just "claude-opus-5-5", Just "claude-opus-5-5", Just "the model that judged"]

  describe "wroteReview" $ do
    let refused =
          PublishRecord
            { publishIssue = 12
            , publishRun = 3
            , publishDryRun = False
            , publishWrites = []
            , publishBoard = ""
            , publishError = Just "GitHub answered 403"
            }
        posted = refused{publishWrites = [writeLine reviewWrite "posted comment 7"]}

    it "says no when the writer wrote nothing, stopped by an error or with nothing to write" $ do
      wroteReview (Just refused) `shouldBe` False
      wroteReview (Just refused{publishError = Nothing}) `shouldBe` False

    it "says yes when no write failed, and when only a write after the review's comment failed" $ do
      wroteReview (Just posted{publishError = Nothing}) `shouldBe` True
      wroteReview (Just posted) `shouldBe` True

    it "says no when the comment written says that the run could not finish" $
      wroteReview (Just refused{publishWrites = ["the bot comment, saying the run could not finish: edited comment 7"]}) `shouldBe` False

    it "says no for a dry run, which lists the writes it would make" $
      wroteReview (Just posted{publishDryRun = True, publishError = Nothing}) `shouldBe` False

    it "says no when the writer left no record" $
      wroteReview Nothing `shouldBe` False
