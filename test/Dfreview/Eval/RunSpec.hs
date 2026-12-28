module Dfreview.Eval.RunSpec (spec) where

import Control.Monad (forM_)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Eval.Run
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..))
import System.Directory (copyFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | The record of a run folder.
recordIn :: FilePath -> IO EvalRecord
recordIn dir = readRecord dir >>= either (fail . T.unpack) pure

spec :: Spec
spec = describe "Dfreview.Eval.Run" $ do
  it "gives the issue and the cutoff of a record" $ do
    let rec =
          EvalRecord
            { recordIssue = 250
            , recordCutoff = Just "2026-06-30T13:03:42Z"
            , recordStarter = Nothing
            , recordTeamStaff = False
            , recordChecks = Nothing
            , recordEvidence = Nothing
            , recordAssessment = Nothing
            , recordError = Nothing
            }
    evalRecordIssue rec `shouldBe` 250
    evalRecordCutoff rec `shouldBe` Just "2026-06-30T13:03:42Z"

  it "reads the verdicts the comment posts" $ do
    -- the verify job posted as Can't verify a Met the refute pass never reached
    rec <- recordIn "test/fixtures/eval-run"
    map verdictVerdict . assessmentVerdicts <$> recordAssessment rec `shouldBe` Just [CannotVerify]

  it "reads the checks of a run an older build made, which list no accounts whose report and no repositories whose code was not read, as checks with none" $ do
    -- the fixture's checks were written before the checks listed them
    rec <- recordIn "test/fixtures/eval-run"
    (checksUnlinked <$> recordChecks rec, checksUnread <$> recordChecks rec) `shouldBe` (Just [], Just [])

  it "takes a start that does not record whether staff of either team started the run as one that cannot show that none did" $ do
    -- the fixture's start was written before the start recorded it
    rec <- recordIn "test/fixtures/eval-run"
    recordTeamStaff rec `shouldBe` True

  it "reads who started the run, and whether its start found them to be staff of either team" $
    withSystemTempDirectory "dfreview-eval-run" $ \dir -> do
      let fixture = "test/fixtures/eval-run"
      forM_ ["checks.json", "evidence.json", "verdicts.json"] $ \name -> copyFile (fixture </> name) (dir </> name)
      start <- TIO.readFile (fixture </> "start.json")
      let readWith fields = do
            TIO.writeFile (dir </> "start.json") (T.replace "\"run\": {" ("\"run\": {" <> fields) start)
            rec <- recordIn dir
            pure (recordStarter rec, recordTeamStaff rec)
      readWith "\"starter\": \"grader\", \"teamStaff\": false, " `shouldReturn` (Just "grader", False)
      readWith "\"starter\": \"staff\", \"teamStaff\": true, " `shouldReturn` (Just "staff", True)

  describe "cutoffProblem" $ do
    let delivered = Just (read "2026-06-30 13:03:42 UTC")
        cutoff = Just "2026-06-30T13:03:42Z"
        ranUpTo at = EvalRecord{recordIssue = 250, recordCutoff = at, recordStarter = Nothing, recordTeamStaff = False, recordChecks = Nothing, recordEvidence = Nothing, recordAssessment = Nothing, recordError = Nothing}
    it "accepts a run cut off where its step 1 was, at the first delivery comment" $
      cutoffProblem delivered cutoff (ranUpTo cutoff) `shouldBe` Nothing

    it "refuses a run that read the issue as it is now, with the reviewers' comments" $
      cutoffProblem delivered Nothing (ranUpTo Nothing) `shouldSatisfy` isJust

    it "refuses a run cut off elsewhere than its step 1" $
      cutoffProblem Nothing cutoff (ranUpTo (Just "2026-07-01T00:00:00Z")) `shouldSatisfy` isJust
