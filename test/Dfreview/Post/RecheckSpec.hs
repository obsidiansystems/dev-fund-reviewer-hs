-- | The second read: which cited claims it drops, which verdicts stand on
-- the claims that survived it, and what a verdict that lost one says
-- instead.
module Dfreview.Post.RecheckSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Config (ThirdParties (..))
import Dfreview.Config.Rules (check)
import Dfreview.GitHub (GhError (..), newGitHub)
import Dfreview.Http (newHttp)
import Dfreview.Json (sha256Hex)
import Dfreview.Post.Recheck
import Dfreview.StandIn (errorStarting)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..), claimIdOf)
import Dfreview.Types.Milestone (Context (..), Criterion (..), CriterionKind (..), IssueRef (..), IssueState (..), ReportComment (..), SpecSource (..), Target (..))
import Dfreview.Types.Milestone qualified as Milestone
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Refutation (..), Verdict (..), notReached)
import Dfreview.Verify.Sources (Facts (..), Sources (..), liveSources)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

criterion :: Criterion
criterion = Criterion{criterionId = "A1", criterionKind = Acceptance, criterionText = "The tool runs.", criterionRaw = Nothing, criterionLine = 1}

claim :: VerifiedClaim
claim =
  VerifiedClaim
    { claimId = "abc123"
    , claimInput = TextAtRef "example/repo" "README.md" 1 2
    , claimTrust = Harness
    , claimStanding = Observed
    , claimSummary = "README.md says it runs"
    , claimQuote = Nothing
    , claimSources = ["https://example.test/readme"]
    }

verdict :: Maybe Refutation -> ItemVerdict
verdict refutation =
  ItemVerdict
    { verdictItem = "A1"
    , verdictVerdict = Met
    , verdictReason = "The README shows the command."
    , verdictChecked = Nothing
    , verdictClaims = ["abc123"]
    , verdictRefutation = refutation
    }

assessment :: Assessment
assessment = Assessment{assessmentVerdicts = [verdict (Just Confirmed)], assessmentClaims = [claim], assessmentModel = "test-model", assessmentStopped = Nothing}

recheckWith :: [VerifiedClaim] -> [Dropped] -> [ItemVerdict]
recheckWith passed dropped =
  recheckedVerdicts $
    applyRecheck [criterion] facts (assessment{assessmentVerdicts = [verdict (Just Confirmed)]}) (Map.fromList [(claimId c, c) | c <- passed]) dropped

-- | The Scan fact the model pass recorded, with the count it read then.
scanClaim :: Text -> VerifiedClaim
scanClaim count =
  VerifiedClaim
    { claimId = claimIdOf input
    , claimInput = input
    , claimTrust = Independent
    , claimStanding = Observed
    , claimSummary = "Scan GET /v1/contracts/abc: /count is " <> count
    , claimQuote = Just count
    , claimSources = ["Scan GET /v1/contracts/abc"]
    }
  where
    input = ScanFact "/v1/contracts/abc" "/count"

-- | An assessment whose one confirmed Met cites this claim.
citing :: VerifiedClaim -> Assessment
citing cited = assessment{assessmentVerdicts = [(verdict (Just Confirmed)){verdictClaims = [claimId cited]}], assessmentClaims = [cited]}

-- | Sources that read nothing but Scan, whose answer to every path holds
-- this count.
scanSources :: Int -> Sources
scanSources count =
  Sources
    { sourceFiles = const Nothing
    , sourceUnread = const Nothing
    , sourceFile = \_ _ -> pure (Left "not read")
    , sourceSearch = \_ _ -> pure []
    , sourcePage = \_ -> pure (Left "not read")
    , sourceVersions = \_ _ -> pure (Right [])
    , sourceReleases = \_ -> pure (Right [])
    , sourceGitHub = \_ -> pure (Left "not read")
    , sourceScan = \_ -> pure (Right (object ["count" .= count]))
    , sourceLog = \_ -> pure Nothing
    }

-- | What the review knew. A Scan fact reads none of it.
facts :: Facts
facts =
  Facts
    { factsContext =
        Context
          { contextIssue = IssueRef{issueRefNumber = 7, issueRefTitle = "Milestone 2", issueRefUrl = "https://example.test/issues/7", issueRefState = Open, issueRefBody = ""}
          , contextSpec = Milestone.Spec{specSource = FromProposal, specMilestone = Nothing, specCriteria = [], specNotJudged = [], specProposal = Nothing, specChampionLines = [], specOrganization = Nothing, specNotes = []}
          , contextDelivery = []
          , contextLater = []
          , contextEarlier = []
          , contextOthers = []
          , contextTargets = []
          }
    , factsChecks = []
    , factsRuns = []
    , factsThirdParties = ThirdParties{thirdPartyOwners = [], thirdPartyHosts = [], thirdPartyEveryPath = []}
    }

-- | The ids of the claims the second read drops, on these sources.
droppedIds :: Sources -> Assessment -> IO [Text]
droppedIds = droppedKnowing facts

-- | As 'droppedIds', in a review that knew these facts.
droppedKnowing :: Facts -> Sources -> Assessment -> IO [Text]
droppedKnowing known sources cited = map droppedId . recheckedDropped <$> recheck sources known [criterion] cited

-- | Lines 1-2 of run a1's log, as the model pass recorded them.
logLines :: VerifiedClaim
logLines =
  VerifiedClaim
    { claimId = claimIdOf input
    , claimInput = input
    , claimTrust = Grantee
    , claimStanding = Stated
    , claimSummary = "lines 1-2 of the log of run a1"
    , claimQuote = Just "test one\ntest two"
    , claimSources = ["run a1 log L1-L2"]
    }
  where
    input = RunLines "a1" 1 2

-- | What run a1 ended with, as the model pass recorded it.
runResult :: VerifiedClaim
runResult = logLines{claimId = claimIdOf input, claimInput = input, claimTrust = Harness, claimQuote = Nothing}
  where
    input = RunResult "a1"

-- | The bytes run a1 wrote to its log.
logged :: ByteString
logged = "test one\ntest two\n"

-- | What the review knew, with run a1, whose log the test host signed
-- with this digest.
withRun :: Text -> Facts
withRun digest =
  facts
    { factsRuns =
        [ RunRecord
            { recordId = "a1"
            , recordRepo = "acme/widget"
            , recordSha = "a1b2c3"
            , recordCommand = "cargo test"
            , recordStatus = Pass
            , recordDetail = "the project's own command exited 0"
            , recordExit = Just 0
            , recordTimedOut = False
            , recordNetwork = Offline
            , recordTests = Nothing
            , recordLog = Just LogFile{logName = "a1.log", logBytes = BS.length logged, logSha256 = digest}
            }
        ]
    }

spec :: Spec
spec = do
  describe "applyRecheck" $ do
    it "keeps a confirmed Met whose claim passed, also beside a dropped claim that it does not cite" $
      forM_ [[], [Dropped "def456" "the source changed"]] $ \dropped ->
        map verdictVerdict (recheckWith [claim] dropped) `shouldBe` [Met]

    it "demotes a verdict whose claim was dropped, and says that a source changed" $
      case recheckWith [] [Dropped "abc123" "the source changed"] of
        [demoted] -> do
          verdictVerdict demoted `shouldBe` CannotVerify
          verdictReason demoted `shouldBe` sourceChanged
        other -> expectationFailure ("expected one verdict, got " <> show (length other))

    it "demotes a verdict that lost one of its two claims, and keeps the other" $ do
      let citesTwo = assessment{assessmentVerdicts = [(verdict (Just Confirmed)){verdictClaims = ["abc123", "def456"]}]}
          rechecked = applyRecheck [criterion] facts citesTwo (Map.fromList [("abc123", claim)]) [Dropped "def456" "the source changed"]
      map (\demoted -> (verdictVerdict demoted, verdictReason demoted, verdictClaims demoted)) (recheckedVerdicts rechecked)
        `shouldBe` [(CannotVerify, sourceChanged, ["abc123"])]

    it "gives the code checks of the review, since a claim on one holds only its id" $ do
      let licensed = check Map.empty "MS-LICENSE" Pass "acme/sdk" "LICENSE is in acme/sdk."
      recheckedChecks (applyRecheck [criterion] facts{factsChecks = [licensed]} assessment Map.empty []) `shouldBe` [licensed]

    it "demotes a verdict the refute pass never looked at" $
      case recheckedVerdicts (applyRecheck [criterion] facts (assessment{assessmentVerdicts = [verdict Nothing]}) (Map.fromList [("abc123", claim)]) []) of
        [demoted] -> do
          verdictVerdict demoted `shouldBe` CannotVerify
          verdictReason demoted `shouldBe` notRefuted
        other -> expectationFailure ("expected one verdict, got " <> show (length other))

    it "says of a criterion no pass reached that the review did not reach it" $ do
      let unreached = (verdict Nothing){verdictVerdict = CannotVerify, verdictReason = notReached, verdictClaims = []}
      map verdictReason (recheckedVerdicts (applyRecheck [criterion] facts (assessment{assessmentVerdicts = [unreached]}) Map.empty []))
        `shouldBe` ["The review did not reach this criterion."]

  describe "recheck" $ do
    it "drops a claim that is not among the claims of the assessment" $
      droppedIds (scanSources 3) ((citing (scanClaim "3")){assessmentClaims = []}) `shouldReturn` [claimId (scanClaim "3")]

    it "drops a claim whose id is not the hash of its location" $
      droppedIds (scanSources 3) (citing ((scanClaim "3"){claimId = "abc123"})) `shouldReturn` ["abc123"]

    it "drops a claim whose source could not be read again" $
      droppedIds ((scanSources 3){sourceScan = \_ -> pure (Left "Scan answered 503 for /v1/contracts/abc")}) (citing (scanClaim "3")) `shouldReturn` [claimId (scanClaim "3")]

    it "drops a claim whose standing changed" $
      droppedIds (scanSources 3) (citing ((scanClaim "3"){claimStanding = Stated})) `shouldReturn` [claimId (scanClaim "3")]

    it "drops a Scan fact whose value changed after the model pass" $
      droppedIds (scanSources 4) (citing (scanClaim "3")) `shouldReturn` [claimId (scanClaim "3")]

    it "keeps a Scan fact whose value is the same" $
      droppedIds (scanSources 3) (citing (scanClaim "3")) `shouldReturn` []

    it "reads again a claim of the assessment that no verdict cites, and keeps it only when it reads the same" $ do
      let uncited = (citing (scanClaim "3")){assessmentVerdicts = []}
          keptAt count = Map.keys . recheckedClaims <$> recheck (scanSources count) facts [criterion] uncited
      keptAt 3 `shouldReturn` [claimId (scanClaim "3")]
      keptAt 4 `shouldReturn` []

    describe "when the delivered code could not be downloaded again" $ do
      let target = Target{targetRepo = "acme/widget", targetSha = "a1b2c3", targetHow = "tag v1.0.0 named in the report", targetGuessed = False, targetBeforeReport = True, targetAlsoNamed = []}
          delivered = facts{factsContext = (factsContext facts){contextTargets = [target, target{targetRepo = "acme/lib"}]}}
          rereadAfter err = droppedKnowing delivered (scanSources 3){sourceFile = \repo _ -> pure (maybe (Left "not read") Right (lookup repo [("acme/lib", "one\ntwo\n")])), sourceUnread = (`lookup` [("acme/widget", err)])}
          droppedAfter err = rereadAfter err . citing
          onCode input = claim{claimId = claimIdOf input, claimInput = input}

      it "stops at a claim on its lines, a path or a name in it, whatever the letter case of the repository in the claim, and says why it was not read" $
        forM_ [TextAtRef "acme/widget" "README.md" 1 2, FileAtRef "acme/widget" "README.md" True, NameAtRef "Acme/Widget" "Widget" True] $ \input ->
          droppedAfter (GhStatus 503 "") (onCode input) `shouldThrow` errorStarting "the delivered code of acme/widget, which a verdict cites, could not be read: GitHub answered 503"

      it "drops the claim when GitHub no longer shows the repository" $ do
        let cited = onCode (TextAtRef "acme/widget" "README.md" 1 2)
        droppedAfter GhNotFound cited `shouldReturn` [claimId cited]

      it "drops a claim on it that no verdict cites, and goes on" $ do
        let uncited = onCode (TextAtRef "acme/widget" "README.md" 1 2)
        rereadAfter (GhStatus 503 "") (citing uncited){assessmentVerdicts = []} `shouldReturn` [claimId uncited]

      it "goes on at a claim that does not read that code" $ do
        let elsewhere = onCode (TextAtRef "acme/sdk" "README.md" 1 2)
        droppedAfter (GhStatus 503 "") elsewhere `shouldReturn` [claimId elsewhere]
        droppedAfter (GhStatus 503 "") (onCode (TextAtRef "acme/lib" "README.md" 1 2)) `shouldReturn` []
        droppedAfter (GhStatus 503 "") (scanClaim "3") `shouldReturn` []

    it "turns a Not met or a Partly met that rests on a run that could show nothing into Can't verify" $ do
      let known = withRun ""
          report =
            ReportComment
              { reportId = 0
              , reportAuthor = "acme"
              , reportCreatedAt = posixSecondsToUTCTime 0
              , reportEditedAt = Nothing
              , reportUrl = ""
              , reportBody = "The widget is delivered."
              }
          stopped =
            known
              { factsContext = (factsContext known){contextDelivery = [report]}
              , factsRuns = [run{recordStatus = Unverified} | run <- factsRuns known]
              }
          becomes kind = do
            let held = (verdict (Just Confirmed)){verdictVerdict = kind, verdictClaims = [claimId runResult]}
            rechecked <- recheck (scanSources 3) stopped [criterion] (citing runResult){assessmentVerdicts = [held]}
            pure (recheckedDropped rechecked, map verdictVerdict (recheckedVerdicts rechecked))
      becomes NotMet `shouldReturn` ([], [CannotVerify])
      becomes Partly `shouldReturn` ([], [CannotVerify])

    it "drops lines of a log whose bytes do not have the digest the test host signed" $
      withSystemTempDirectory "dfreview-recheck" $ \dir -> do
        createDirectoryIfMissing True (dir </> "logs")
        BS.writeFile (dir </> "logs" </> "a1.log") logged
        http <- newHttp 1000
        gitHub <- newGitHub
        let reread digest = do
              sources <- liveSources gitHub http dir (withRun digest)
              droppedKnowing (withRun digest) sources (citing logLines)
        reread (sha256Hex logged) `shouldReturn` []
        reread (sha256Hex "other bytes") `shouldReturn` [claimId logLines]
