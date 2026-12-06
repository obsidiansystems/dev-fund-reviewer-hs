module Dfreview.Spec.ScopeSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Criteria (Draft (..))
import Dfreview.Spec.Page (pageOf)
import Dfreview.Spec.Scope
import Dfreview.Spec.Sections (milestoneSections)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Scope" $ do
  sample <- runIO (pageOf <$> sampleText)
  it "judges this grant's dogfooding clause at every milestone and drops how the Fund decides" $ do
    let sections = milestoneSections sample
        atOne = scope sample sections "1"
        atThree = scope sample sections "3"
        dogfooding =
          "The bot reviews every milestone of this grant itself, using what has been delivered up to that point, and the grader checks that report with the rest."
    map draftText (scopedJudged atOne) `shouldBe` [dogfooding]
    scopedNotJudged atOne `shouldBe` []
    scopedDropped atOne `shouldBe` 2
    map draftText (scopedJudged atThree) `shouldBe` [dogfooding]
    scopedNotJudged atThree `shouldBe` []
    scopedDropped atThree `shouldBe` 2

  it "sends items that name no milestone to the last milestone, and not to milestone 1" $ do
    let wide = pageOf wideStyle
        sections = milestoneSections wide
        atOne = scope wide sections "1"
        atThree = scope wide sections "3"
        grantWide = "The final report covers the whole grant."
    map draftText (scopedJudged atOne)
      `shouldMatchList` [ "Each milestone is accepted when its deliverables are merged."
                        , "(M1) The wallet signs transfers for every user."
                        ]
    scopedNotJudged atOne
      `shouldMatchList` [ grantWide
                        , "Milestone 2: the beta API is live for every user."
                        , "At Milestone 3, the adoption count is 10."
                        , "From Milestone 2 onward, each release has notes."
                        , "Upon completion of all milestones, the final report is published."
                        ]
    map draftText (scopedJudged atThree)
      `shouldMatchList` [ "Each milestone is accepted when its deliverables are merged."
                        , grantWide
                        , "At Milestone 3, the adoption count is 10."
                        , "From Milestone 2 onward, each release has notes."
                        , "Upon completion of all milestones, the final report is published."
                        ]
    scopedNotJudged atThree
      `shouldMatchList` [ "Milestone 2: the beta API is live for every user."
                        , "(M1) The wallet signs transfers for every user."
                        ]
    scopedDropped atOne `shouldBe` 2

  it "makes every item this milestone's when the proposal has one milestone" $ do
    let page = pageOf oneMilestone
        sections = milestoneSections page
        result = scope page sections "1"
    map draftText (scopedJudged result)
      `shouldBe` ["The final report covers the whole grant."]
    scopedNotJudged result `shouldBe` []

sampleText :: IO Text
sampleText = T.pack <$> readFile "test/fixtures/proposal-table-style.md"

wideStyle :: Text
wideStyle =
  T.unlines
    [ "## Milestone 1: Alpha"
    , "- **Deliverables:** A wallet for every user."
    , ""
    , "## Milestone 2: Beta"
    , "- **Deliverables:** A beta for every user."
    , ""
    , "## Milestone 3: Gamma"
    , "- **Deliverables:** A report for every user."
    , ""
    , "## Acceptance Criteria"
    , ""
    , "Each milestone is accepted when its deliverables are merged."
    , ""
    , "The final report covers the whole grant."
    , ""
    , "Milestone 2: the beta API is live for every user."
    , ""
    , "At Milestone 3, the adoption count is 10."
    , ""
    , "(M1) The wallet signs transfers for every user."
    , ""
    , "From Milestone 2 onward, each release has notes."
    , ""
    , "The Tech & Ops Committee accepts each milestone against the criteria above."
    , ""
    , "Upon completion of all milestones, the final report is published."
    , ""
    , "Payment is released upon acceptance."
    ]

oneMilestone :: Text
oneMilestone =
  T.unlines
    [ "## Milestone 1: Alpha"
    , "- **Deliverables:** A wallet for every user."
    , ""
    , "## Acceptance Criteria"
    , ""
    , "The final report covers the whole grant."
    ]
