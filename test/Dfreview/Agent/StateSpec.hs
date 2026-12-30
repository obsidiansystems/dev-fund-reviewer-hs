-- | What a consumer notices of the shared state: a second answer for an
-- item replaces the first, a run is queued on the end or in the place of the
-- one that has its id, and the refute pass's confirm and revise mark the
-- verdict they looked at.
module Dfreview.Agent.StateSpec (spec) where

import Control.Monad (void)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Dfreview.Agent.Canned (noSources)
import Dfreview.Agent.State
import Dfreview.Config (ThirdParties (..))
import Dfreview.Types.Claim (ClaimInput (..), Standing (..), Trust (..), VerifiedClaim (..))
import Dfreview.Types.Evidence (DroppedAsk (..), MapStatus (..), Mapping (..))
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), SpecSource (..))
import Dfreview.Types.Milestone qualified as MS
import Dfreview.Types.Sandbox (QueuedRun (..), RunTemplate (..))
import Dfreview.Types.Verdict (ItemVerdict (..), Refutation (..), Verdict (..))
import Dfreview.Verify.Claims.Common (verified)
import Dfreview.Verify.Sources (Facts (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "setEvidence" $
    it "replaces an earlier mapping for the same item" $
      let state = setEvidence "D1" (mapping "D1" MapEvidence) (emptyState'{agentMappings = [mapping "D1" MapNone]})
       in map mappingItem (agentMappings state) `shouldBe` ["D1"]

  describe "dropAsk" $
    it "replaces an earlier drop of the same item and keeps the others" $
      let dropping item cited = DroppedAsk{droppedItem = item, droppedReason = "", droppedClaims = [cited]}
          state = dropAsk (dropping "EC-06" "bbb222") emptyState'{agentDropped = [dropping "EC-06" "aaa111", dropping "EC-12" "aaa111"]}
       in agentDropped state `shouldBe` [dropping "EC-06" "bbb222", dropping "EC-12" "aaa111"]

  describe "takeOver" $
    it "starts from the claims and the verdicts of an earlier pass, and lets each page that its claims quote be opened" $ do
      let claimed input = verified input Web Stated "what code read there" Nothing []
          claims = [claimed (UrlText "https://docs.acme.dev/guide" "Install with npm."), claimed (RunResult "a1")]
          state = takeOver claims [verdictOf "D1"] emptyState'
      agentClaims state `shouldBe` Map.fromList [(claimId claim, claim) | claim <- claims]
      agentVerdicts state `shouldBe` Map.singleton "D1" (verdictOf "D1")
      agentAddresses state `shouldBe` Set.singleton "https://docs.acme.dev/guide"

  describe "addAddresses" $
    it "keeps the addresses that were given before" $
      let state = addAddresses ["https://docs.acme.dev/next"] (addAddresses ["https://docs.acme.dev/guide"] emptyState')
       in agentAddresses state `shouldBe` Set.fromList ["https://docs.acme.dev/guide", "https://docs.acme.dev/next"]

  describe "addQuotedPages" $
    it "adds the pages that the claims quote to the addresses that were given before" $ do
      let claimed input = verified input Web Stated "what code read there" Nothing []
          claims = [claimed (UrlText "https://docs.acme.dev/guide" "Install with npm."), claimed (RunResult "a1")]
      agentAddresses (addQuotedPages claims (addAddresses ["https://docs.acme.dev/next"] emptyState'))
        `shouldBe` Set.fromList ["https://docs.acme.dev/guide", "https://docs.acme.dev/next"]

  describe "setVerdict and reviseVerdict" $ do
    it "records a verdict by item" $
      void (Map.lookup "D1" (agentVerdicts (setVerdict (verdictOf "D1") emptyState')))
        `shouldBe` Just ()

    it "marks a revision with what broke the old one" $
      let state = reviseVerdict "D1" "the run failed" (verdictOf "D1") (setVerdict (verdictOf "D1") emptyState')
       in fmap verdictRefutation (Map.lookup "D1" (agentVerdicts state))
            `shouldBe` Just (Just (Revised "the run failed"))

  describe "confirmVerdict" $
    it "marks the verdict confirmed" $
      let state = confirmVerdict "D1" (setVerdict (verdictOf "D1") emptyState')
       in fmap verdictRefutation (Map.lookup "D1" (agentVerdicts state))
            `shouldBe` Just (Just Confirmed)

  describe "queueRun and nextRunId" $ do
    it "names the next run a1, a2, ..." $ do
      nextRunId [] `shouldBe` "a1"
      nextRunId [runOf "a1"] `shouldBe` "a2"

    it "appends the run to the queue" $
      map queuedId (agentQueued (queueRun (runOf "a1") Nothing emptyState')) `shouldBe` ["a1"]

    it "puts a run with the id of a queued one in its place, and the line that its step cites in the place of the first line" $ do
      let again = (runOf "a1"){queuedEnv = [("TEST_PARTY", "LOCALNET_ALICE_PARTY")]}
          state = queueRun again (Just (ReportText 1 2 2)) (queueRun (runOf "a2") Nothing (queueRun (runOf "a1") (Just (ReportText 1 1 1)) emptyState'))
      agentQueued state `shouldBe` [again, runOf "a2"]
      agentSteps state `shouldBe` Map.singleton "a1" (ReportText 1 2 2)

  describe "sameRun" $
    it "knows a run by its repository, template, arguments and network, and not by its id or its variables" $
      map
        (sameRun (runOf "a1"))
        [ (runOf "a2"){queuedEnv = [("TEST_PARTY", "LOCALNET_ALICE_PARTY")]}
        , (runOf "a1"){queuedRepo = "acme/cli"}
        , (runOf "a1"){queuedTemplate = CargoBuild}
        , (runOf "a1"){queuedArgs = ["--locked"]}
        , (runOf "a1"){queuedLocalnet = True}
        ]
        `shouldBe` [True, False, False, False, False]

emptyState' :: AgentState
emptyState' = emptyState noSources noFacts True

noFacts :: Facts
noFacts =
  Facts
    { factsContext = Context issue emptySpec [] [] [] [] []
    , factsChecks = []
    , factsRuns = []
    , factsThirdParties = ThirdParties [] [] []
    }

issue :: IssueRef
issue = IssueRef 7 "Milestone 2" "https://example.org" Open ""

emptySpec :: MS.Spec
emptySpec =
  MS.Spec
    { specSource = FromIssue "the issue names no proposal"
    , specMilestone = Nothing
    , specCriteria = []
    , specNotJudged = []
    , specProposal = Nothing
    , specChampionLines = []
    , specOrganization = Nothing
    , specNotes = []
    }

mapping :: Text -> MapStatus -> Mapping
mapping item status = Mapping{mappingItem = item, mappingStatus = status, mappingClaims = []}

verdictOf :: Text -> ItemVerdict
verdictOf item =
  ItemVerdict
    { verdictItem = item
    , verdictVerdict = Met
    , verdictReason = "the source says so"
    , verdictChecked = Nothing
    , verdictClaims = []
    , verdictRefutation = Nothing
    }

runOf :: Text -> QueuedRun
runOf ident = QueuedRun{queuedId = ident, queuedRepo = "acme/widget", queuedTemplate = CargoTest, queuedArgs = [], queuedLocalnet = False, queuedEnv = []}
