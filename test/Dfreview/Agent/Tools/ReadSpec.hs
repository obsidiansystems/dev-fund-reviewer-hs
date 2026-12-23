-- | Which pages the model may open with read_page and quote in a claim,
-- and which repositories it may search with search_code.
module Dfreview.Agent.Tools.ReadSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Agent.Pass (Tool (..))
import Dfreview.Agent.State (AgentState (..), emptyState)
import Dfreview.Agent.Tools.Decide (recordClaimTool)
import Dfreview.Agent.Tools.Read (pageRefusal, searchCodeTool)
import Dfreview.Agent.Wire (refusal)
import Dfreview.Config (ThirdParties (..))
import Dfreview.Types.Milestone
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Test.Hspec hiding (Spec, context)
import Test.Hspec qualified as H

spec :: H.Spec
spec = do
  describe "pageRefusal" $ do
    it "opens an address the delivery report gives whole" $
      pageRefusal facts Set.empty "https://docs.acme.dev/guide" `shouldBe` Nothing

    it "refuses an address the milestone does not give" $
      pageRefusal facts Set.empty "https://attacker.example/collect" `shouldNotBe` Nothing

    it "refuses a longer address that only starts with one the report gives" $
      pageRefusal facts Set.empty "https://docs.acme.dev/guide/../secret" `shouldNotBe` Nothing

    it "opens an address a page already read gave" $
      pageRefusal facts (Set.fromList ["https://docs.acme.dev/next"]) "https://docs.acme.dev/next" `shouldBe` Nothing

    it "refuses another issue of the Fund even when the report links it" $
      pageRefusal facts Set.empty "https://github.com/canton-foundation/canton-dev-fund/issues/7" `shouldNotBe` Nothing

    it "refuses plain http" $
      pageRefusal facts Set.empty "http://docs.acme.dev/guide" `shouldNotBe` Nothing

  describe "record_claim" $ do
    it "refuses a quote from a page that read_page does not open, and asks the source for a page that it opens" $ do
      let quoted seen url = recorded seen ("{\"type\":\"URL_TEXT\",\"url\":\"" <> url <> "\",\"quote\":\"Install with npm.\"}")
          page = "https://docs.acme.example/x"
          asked = refusal "the page could not be read: not read"
      quoted [] page
        `shouldReturn` refusal "a URL_TEXT claim quotes a page that read_page opens, and it does not open https://docs.acme.example/x: the address does not appear whole in the issue, the proposal, the delivery report or a page already read"
      quoted [page] page `shouldReturn` asked
      quoted [] "https://docs.acme.dev/guide" `shouldReturn` asked

    it "asks for no page when the claim quotes none" $
      recorded [] "{\"type\":\"RUN_RESULT\",\"run_id\":\"a1\"}" `shouldReturn` refusal "no run a1 in this review"

  describe "search_code" $ do
    it "answers an error, not zero hits, for a repository the review could not read" $
      search "acme/big" `shouldReturn` object ["error" .= ("the review read no repository named acme/big" :: Text)]

    it "answers an error for a repository name that differs only in letter case" $
      search "Acme/Widget" `shouldReturn` object ["error" .= ("the review read no repository named Acme/Widget" :: Text)]

-- | What record_claim answers to a claim, when the pages already read
-- gave these addresses.
recorded :: [Text] -> Text -> IO Value
recorded seen claim = snd <$> toolRun recordClaimTool state (object ["claim" .= claim])
  where
    state = (emptyState sources facts False){agentPageLinks = Set.fromList seen}

-- | What search_code answers to a search for "compress" in a repository.
search :: Text -> IO Value
search repo = snd <$> toolRun searchCodeTool (emptyState sources facts False) (object ["repo" .= repo, "words" .= ("compress" :: Text)])

-- | The review read the code of acme/widget and of no other repository.
sources :: Sources
sources =
  Sources
    { sourceFiles = \repo -> if repo == "acme/widget" then Just ["src/lib.rs"] else Nothing
    , sourceFile = \_ _ -> pure Nothing
    , sourceSearch = \_ _ -> pure []
    , sourcePage = \_ -> pure (Left "not read")
    , sourceVersions = \_ _ -> pure (Right [])
    , sourceReleases = \_ -> pure (Right [])
    , sourceScan = \_ -> pure (Left "not read")
    , sourceLog = \_ -> pure Nothing
    }

facts :: Facts
facts =
  Facts
    { factsContext = milestone
    , factsChecks = []
    , factsRuns = []
    , factsThirdParties = ThirdParties{thirdPartyOwners = [], thirdPartyHosts = []}
    }

milestone :: Context
milestone =
  Context
    { contextIssue =
        IssueRef
          { issueRefNumber = 42
          , issueRefTitle = "Milestone 1"
          , issueRefUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/42"
          , issueRefState = Open
          , issueRefBody = ""
          }
    , contextSpec =
        Spec
          { specSource = FromProposal
          , specMilestone = Just "1"
          , specCriteria = []
          , specNotJudged = []
          , specProposal = Nothing
          , specChampionLines = []
          , specOrganization = Nothing
          , specNotes = []
          }
    , contextDelivery = [report "The guide is at https://docs.acme.dev/guide. See also https://github.com/canton-foundation/canton-dev-fund/issues/7."]
    , contextLater = []
    , contextTargets = []
    }

report :: Text -> ReportComment
report body =
  ReportComment
    { reportId = 1
    , reportAuthor = "acme"
    , reportCreatedAt = UTCTime (fromGregorian 2026 1 5) 0
    , reportEditedAt = Nothing
    , reportUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/42#issuecomment-1"
    , reportBody = body
    }
