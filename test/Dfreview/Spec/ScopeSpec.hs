module Dfreview.Spec.ScopeSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Page (pageOf)
import Dfreview.Spec.Plan (planOf)
import Dfreview.Spec.Process (isProcess, onlyDeliverables, restatesDeliverables)
import Dfreview.Spec.Scope
import Dfreview.Spec.Sections (layoutOf)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import Test.Hspec

-- | The scope a sentence gives in a proposal with three milestones.
scopeOf :: Text -> Maybe Scope
scopeOf = scopeIn (planOf page (layoutOf page))
  where
    page = pageOf threeMilestones

spec :: Spec
spec = describe "Dfreview.Spec.Scope" $ do
  it "sets a sentence for every milestone when it says so" $ do
    scopeOf "Each milestone is accepted when its deliverables are merged." `shouldBe` Just Every
    scopeOf "All code of every milestone is published under Apache 2.0." `shouldBe` Just Every
    scopeOf "A milestone is considered delivered when:" `shouldBe` Just Every
    scopeOf "A milestone is delivered when:" `shouldBe` Just Every
    scopeOf "Milestones will be deemed complete when:" `shouldBe` Just Every
    scopeOf "The team says so when a milestone is delivered late." `shouldBe` Nothing

  it "gives no scope to a sentence that names no milestone" $
    scopeOf "The final report covers the whole grant." `shouldBe` Nothing

  it "reads a milestone at the start, in brackets, and after a word of time as the scope" $ do
    scopeOf "Milestone 2: the beta API is live for every user." `shouldBe` Just (Named ["2"])
    scopeOf "(M1) The wallet signs transfers for every user." `shouldBe` Just (Named ["1"])
    scopeOf "At Milestone 3, the adoption count is 10." `shouldBe` Just (Named ["3"])
    scopeOf "The client is on crates.io by M2." `shouldBe` Just (Named ["2"])

  it "reads a range of milestones from the proposal's own milestones" $ do
    scopeOf "From Milestone 2 onward, each release has notes." `shouldBe` Just (Named ["2", "3"])
    scopeOf "Each milestone after Milestone 1 ships release notes." `shouldBe` Just (Named ["2", "3"])
    scopeOf "Every milestone up to Milestone 2 is reviewed by the grader." `shouldBe` Just (Named ["1", "2"])
    scopeOf "Milestones 1-2: all code has tests." `shouldBe` Just (Named ["1", "2"])
    -- "on" is part of a range only alone
    scopeOf "From Milestone 2 on, each release has notes." `shouldBe` Just (Named ["2", "3"])
    scopeOf "The committee accepts the work for Milestone 2 on the following:" `shouldBe` Just (Named ["2"])

  it "gives no scope to a milestone named in passing" $ do
    scopeOf "The crates built in M1 are documented." `shouldBe` Nothing
    scopeOf "The audit covers code from Milestone 1." `shouldBe` Nothing

  it "reads a part of the review that is the milestone's own" $
    scopeOf "The Milestone 3 adoption gate is met." `shouldBe` Just (Named ["3"])

  it "reads the last milestone by its place" $
    scopeOf "The final milestone includes a security audit." `shouldBe` Just (Named ["3"])

  it "takes all milestones after their completion for the end of the grant" $
    scopeOf "Upon completion of all milestones, the final report is published." `shouldBe` Nothing

  it "reads every milestone that a text names, in passing or after an \"or\" too" $ do
    let page = pageOf threeMilestones
        named = milestonesIn (planOf page (layoutOf page))
    named "Before Milestone 2 or 3, the crates built in M1 are documented." `shouldBe` ["2", "3", "1"]
    named "The audit is public." `shouldBe` []

  it "tells sentences about how the Fund decides from criteria" $ do
    isProcess "The Tech & Ops Committee accepts each milestone against the criteria above." `shouldBe` True
    isProcess "Payment is released upon acceptance." `shouldBe` True
    isProcess "Each milestone will be reviewed and accepted by the committee." `shouldBe` True
    isProcess "Acceptance: The committee reviews each milestone." `shouldBe` True
    isProcess "The committee reviews the published SDK." `shouldBe` False
    isProcess "Each milestone is reviewed by an independent auditor." `shouldBe` False
    isProcess "**M1, M2 and M4 (1,922,000 CC)** pay on delivery acceptance." `shouldBe` True
    isProcess "Milestone 3 pays upon acceptance." `shouldBe` True
    isProcess "Each milestone pays on committee acceptance." `shouldBe` True
    isProcess "M1–M3 & M5.1 pay on acceptance." `shouldBe` True
    isProcess "Milestones 1 through 3a pay on acceptance." `shouldBe` True
    isProcess "Payment: M1/M2 and M4 to M6 pay on acceptance." `shouldBe` True
    isProcess "M3 pays on acceptance of the release, and on 3 purchases on MainNet." `shouldBe` False
    isProcess "M3 pays when the release is accepted and 3 purchases on MainNet are complete." `shouldBe` False

  it "tells a criterion that only asks for the deliverables from one that asks for more" $ do
    onlyDeliverables "All deliverables completed as specified for each milestone." `shouldBe` True
    onlyDeliverables "**Deliverables are completed as specified**" `shouldBe` True
    onlyDeliverables "The deliverables completed as specified for the milestone." `shouldBe` True
    onlyDeliverables "Deliverables completed as specified for this milestone" `shouldBe` True
    onlyDeliverables "Deliverables completed as specified, with runnable artifacts." `shouldBe` False
    onlyDeliverables "Documentation deliverables completed as specified." `shouldBe` False
    onlyDeliverables "alignment with stated value metrics." `shouldBe` True
    onlyDeliverables "Alignment with the stated value metrics" `shouldBe` True
    onlyDeliverables "Alignment with stated value metrics: 500 users a month." `shouldBe` False

  it "says that a criterion repeats the deliverables when it only asks for them and the milestone lists some" $ do
    let wallet = Criterion{criterionId = "D1", criterionKind = Deliverable, criterionText = "A wallet for every user.", criterionRaw = Nothing, criterionLine = 1}
        completed = Criterion{criterionId = "A1", criterionKind = Acceptance, criterionText = "Deliverables completed as specified.", criterionRaw = Nothing, criterionLine = 2}
    map (restatesDeliverables [wallet, completed]) [wallet, completed] `shouldBe` [False, True]
    restatesDeliverables [completed] completed `shouldBe` False

threeMilestones :: Text
threeMilestones =
  T.unlines
    [ "## Milestone 1: Alpha"
    , "- **Deliverables:** A wallet for every user."
    , ""
    , "## Milestone 2: Beta"
    , "- **Deliverables:** A beta for every user."
    , ""
    , "## Milestone 3: Gamma"
    , "- **Deliverables:** A report for every user."
    ]
