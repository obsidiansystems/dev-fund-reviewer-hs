module Dfreview.Eval.RunSpec (spec) where

import Data.Text qualified as T
import Dfreview.Eval.Run
import Dfreview.Json (readJsonFile)
import Dfreview.Types.Artifacts (EvidenceArtifact, StaticAnalysisArtifact (..))
import Dfreview.Types.Run (RunInfo (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import Dfreview.Types.Writes (StartArtifact (..))
import System.FilePath ((</>))
import Test.Hspec

-- | The record of a run folder.
recordIn :: FilePath -> IO EvalRecord
recordIn dir = readRecord dir >>= either (fail . T.unpack) pure

spec :: Spec
spec = describe "Dfreview.Eval.Run" $ do
  it "reads the verdicts the comment posts" $ do
    -- the verify job posted as Can't verify a Met the refute pass never reached
    rec <- recordIn "test/fixtures/eval-run"
    map verdictVerdict . assessmentVerdicts <$> recordAssessment rec `shouldBe` Just [CannotVerify]

  it "reads the checks of a run an older build made, which list no accounts whose report or comment, no comments and no repositories whose code was not read, as checks with none" $ do
    -- the fixture's checks were written before the checks listed them
    rec <- recordIn "test/fixtures/eval-run"
    (checksUnlinked <$> recordChecks rec, checksUnlinkedCommenters <$> recordChecks rec, checksBareComments <$> recordChecks rec, checksUnread <$> recordChecks rec)
      `shouldBe` (Just [], Just [], Just [], Just [])

  it "takes a start that does not record whether staff of either team started the run as one that cannot show that none did" $ do
    -- the fixture's start was written before the start recorded it
    rec <- recordIn "test/fixtures/eval-run"
    recordTeamStaff rec `shouldBe` True

  describe "recordOf" $
    it "takes who started the run, and counts as staff a starter the start found to be, or did not record" $ do
      (start, checks, evidence, posted) <- fixtureFiles
      let startedBy starter staff =
            let rec = recordOf start{startRun = (startRun start){runStarter = starter, runTeamStaff = staff}} checks evidence posted
             in (recordStarter rec, recordTeamStaff rec)
      map (uncurry startedBy) [(Just "grader", Just False), (Just "staff", Just True), (Nothing, Nothing)]
        `shouldBe` [(Just "grader", False), (Just "staff", True), (Nothing, True)]

  describe "cutoffProblem" $ do
    let delivered = Just (read "2026-06-30 13:03:42 UTC")
        cutoff = Just "2026-06-30T13:03:42Z"
        ranUpTo at = EvalRecord{recordIssue = 250, recordCutoff = at, recordStarter = Nothing, recordTeamStaff = False, recordChecks = Nothing, recordEvidence = Nothing, recordAssessment = Nothing, recordError = Nothing}
    it "accepts a run cut off where its step 1 was, at the first delivery comment" $
      cutoffProblem delivered cutoff (ranUpTo cutoff) `shouldBe` Nothing

    it "refuses a run that read the issue as it is now, with the reviewers' comments" $
      cutoffProblem delivered Nothing (ranUpTo Nothing)
        `shouldBe` Just "the run of 250 saw the issue as it is now, not up to its first delivery comment at 2026-06-30T13:03:42Z"

    it "refuses a run cut off elsewhere than its step 1" $
      cutoffProblem Nothing cutoff (ranUpTo (Just "2026-07-01T00:00:00Z"))
        `shouldBe` Just "the run of 250 saw the issue up to 2026-07-01T00:00:00Z, and step 1 up to 2026-06-30T13:03:42Z"

    it "refuses a run cut off where its step 1 was, when that is past the first delivery comment" $
      cutoffProblem delivered (Just "2026-07-01T00:00:00Z") (ranUpTo (Just "2026-07-01T00:00:00Z"))
        `shouldBe` Just "the run of 250 saw the issue up to 2026-07-01T00:00:00Z, not up to its first delivery comment at 2026-06-30T13:03:42Z"

-- | The four files of the fixture's run folder, as 'readRecord' reads them.
fixtureFiles :: IO (StartArtifact, StaticAnalysisArtifact, EvidenceArtifact, Assessment)
fixtureFiles = do
  let file name = readJsonFile ("test/fixtures/eval-run" </> name) >>= either (fail . T.unpack) pure
  (,,,) <$> file "start.json" <*> file "checks.json" <*> file "evidence.json" <*> file "verdicts.json"
