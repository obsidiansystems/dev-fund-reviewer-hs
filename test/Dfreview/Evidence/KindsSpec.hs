-- | The kinds of a milestone, read from the words of its criteria: a word
-- a negation stands before types nothing, and neither does a word cut
-- from a longer one or other teams' use in production; a step on the
-- ledger types a node. A package version the report names, with a scope
-- or without, types code.
module Dfreview.Evidence.KindsSpec (spec) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Dfreview.Evidence.Checklist.Words (Kind (..))
import Dfreview.Evidence.Kinds (milestoneKinds, namesOwnReview, namesPackage, saidIn)
import Dfreview.Regex (regexI)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Evidence.Kinds" $ do
  it "reads no audit from a criterion that says the work is not audited, or that asks for a threat model or a security audit of the team's own" $ do
    filter (Set.member Audit . kindsOf) notAudited `shouldBe` []
    filter (not . Set.member Audit . kindsOf) ["An independent audit of the wallet adapter by an outside firm", "An internal and an external security audit", "External and internal security audits of the contracts"] `shouldBe` []

  it "reads no deployment from other teams' use in production" $ do
    filter (Set.member Deployed . kindsOf) othersProduction `shouldBe` []
    filter (not . Set.member Deployed . kindsOf) ["The indexer runs in production on MainNet", "The indexer is used in production by our own app"] `shouldBe` []

  it "reads a deployment from a public one on a named network, and none from a network's own or from one that tests run against" $ do
    filter (Set.member Deployed . kindsOf) ["Its tests run against a public TestNet instance", "The SDK is tested on a public TestNet instance", "Integration tests pass on the public TestNet deployment", "The integration tests run on a public TestNet instance"] `shouldBe` []
    filter (not . Set.member Deployed . kindsOf) ["Public testnet deployment operated by the team", "A public TestNet instance that other teams can try"] `shouldBe` []
    Set.member Deployed (kindsOf "Resolve the issues that arise during MainNet deployment") `shouldBe` False

  it "reads no kind from a word cut from a longer one" $
    kindsOf "Deliver the provider dashboard with an audit trail" `shouldBe` Set.fromList [Deployed]

  it "reads docs from a criterion that asks for a README, or for several" $
    filter (not . Set.member Docs . kindsOf) ["A README that covers each flow", "READMEs that cover each flow"] `shouldBe` []

  it "reads a node from a step on the ledger, and none from a verb alone" $ do
    filter (not . Set.member Node . kindsOf) ledgerSteps `shouldBe` []
    Set.member Node (kindsOf "Initial SDK surface for create/query/withdraw/cancel") `shouldBe` False

  it "reads a node from LocalNet written in two words" $
    Set.member Node (kindsOf "The flow runs on a Canton Local Net") `shouldBe` True

  it "reads code from a package version the report names, with a scope or without one" $ do
    let kindsWith report = milestoneKinds ["Localnet initial release"] report []
    map (Set.member Code . kindsWith) ["Published as `network-manager@0.1.0`.", "Published as `@acme/network-manager@0.1.0-beta.1`.", "Published on npm."]
      `shouldBe` [True, True, False]

  describe "saidIn" $
    it "finds a word of the pattern, but not one that a negation stands before on its line" $
      map (saidIn (regexI "\\baudit\\w*")) ["The wallet was audited.", "The wallet was not yet audited.", "The scope is not final\nThe wallet was audited.", "No audit, but the adapter was audited.", "The wallet was tested."]
        `shouldBe` [True, False, True, True, False]

  describe "namesOwnReview" $
    it "holds for an internal audit, an internal security review and a penetration test, and not for an audit trail, another firm's audit or a review that a negation stands before" $ do
      let own = ["Internal audit of the contracts", "An internal security audit", "Internal security reviews of the wallet", "A penetration test", "Internal penetration testing", "A pen-test of the wallet", "A pentest by the team"]
      filter namesOwnReview (own <> ["An audit trail of each vote", "An internal audit log of each signature", "An audit by an outside firm", "An internal review of the docs", "A wallet with no internal audit"]) `shouldBe` own

  describe "namesPackage" $
    it "holds for a package and its version in backticks, with a scope or without one, and not without the backticks, the version or its third number" $
      map namesPackage ["Publish `@acme/cli@1.2.0-beta.1`.", "Publish `acme-cli@1.2.0`.", "Publish acme-cli@1.2.0.", "Publish `acme-cli`.", "Publish `acme-cli@1.2`."]
        `shouldBe` [True, True, False, False, False]

-- | The kinds of a milestone with this one criterion and an empty report.
kindsOf :: Text -> Set Kind
kindsOf criterion = milestoneKinds [criterion] "" []

-- | Criteria that say the work is not audited, short and long, and some that
-- ask for what the team does itself: a threat model, an audit, a security
-- review and a penetration test.
notAudited :: [Text]
notAudited =
  [ "The code has not yet been audited."
  , "The code hasn't been audited."
  , "The wallet isn't audited yet"
  , "Reference templates, which are explicitly not production-audited integrations"
  , "A wallet adapter with no audit"
  , "Non-audited example apps"
  , "An architecture note and an initial threat model"
  , "Internal security audit"
  , "An internal security review of the wallet"
  , "Internal audit of the contracts"
  , "Internal penetration test"
  ]

-- | Criteria that say other teams use the work in production.
othersProduction :: [Text]
othersProduction =
  [ "At least 3 teams use the wallet kit in production"
  , "Three partner apps run the library in production"
  , "The SDK is used in production by two teams"
  ]

-- | Criteria that name a step on the ledger.
ledgerSteps :: [Text]
ledgerSteps =
  [ "Demonstrate codegen -> submit command -> observe transaction -> query ACS"
  , "Observe the transaction in the update stream"
  , "Query the ACS after the transfer"
  , "The sample app reads back the transaction"
  , "Query the active contract set over JSON"
  , "Allocate a party"
  , "Upload a DAR"
  , "Exercise a choice from the CLI"
  ]
