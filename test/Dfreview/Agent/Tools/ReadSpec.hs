-- | Which pages the model may open with read_page.
module Dfreview.Agent.Tools.ReadSpec (spec) where

import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Agent.Tools.Read (pageRefusal)
import Dfreview.Config (ThirdParties (..))
import Dfreview.Types.Milestone
import Dfreview.Verify.Sources (Facts (..))
import Test.Hspec hiding (Spec, context)
import Test.Hspec qualified as H

spec :: H.Spec
spec = describe "pageRefusal" $ do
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
          , specChampionLine = Nothing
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
