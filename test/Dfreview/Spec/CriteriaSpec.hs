module Dfreview.Spec.CriteriaSpec (spec) where

import Control.Exception (evaluate)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Find (findSection)
import Dfreview.Spec.Milestone (Reading (..), milestoneReading, readingCriteria)
import Dfreview.Spec.Page (pageOf)
import Dfreview.Spec.Reference (milestoneOf)
import Dfreview.Spec.Sections (layoutOf)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Criteria" $ do
  text <- runIO sampleText
  it "makes one acceptance criterion per sentence of Milestone 2's Done when cell" $ do
    let criteria = maybe [] readingItems (readingFor text "2")
    map criterionId criteria `shouldBe` ["A1", "A2", "A3", "A4", "A5", "A6"]
    map criterionKind criteria `shouldBe` replicate 6 Acceptance
    map criterionText criteria
      `shouldBe` [ "The bot goes through another team's web UI steps in a headless browser."
                 , "It posts its code, architecture and security review."
                 , "A reviewer says in the issue what it got right and wrong."
                 , "The bot runs twice on this milestone's own delivery and on at least 20 new deliveries from other grants outside the held-out 20."
                 , "The grader finds at least 90% of the first run's evidence checks and verdicts correct."
                 , "Findings and how often the two runs agree are reported separately."
                 ]

  it "reads eight acceptance criteria from Milestone 1's Done when cell, and one more that holds for every milestone" $ do
    let reading = readingFor text "1"
    fmap (map criterionId . readingItems) reading `shouldBe` Just ["A1", "A2", "A3", "A4", "A5", "A6", "A7", "A8"]
    fmap (map criterionId . readingGeneral) reading `shouldBe` Just ["A9"]

  it "reads labelled bullets, joins nested bullets and drops short items" $ do
    let criteria = criteriaOf headingStyle "1"
    map criterionId criteria `shouldBe` ["D1", "A1"]
    map criterionText criteria
      `shouldBe` [ "A wallet for the Canton Network.; It works on MainNet."
                 , "The wallet signs a transfer to another account.; It does so in under two seconds."
                 ]

  it "reads unlabelled bullets as deliverables" $ do
    let criteria = criteriaOf unlabelled "1"
    map criterionId criteria `shouldBe` ["D1", "D2"]
    map criterionKind criteria `shouldBe` [Deliverable, Deliverable]

  -- Each of these took minutes when the reader looked lines up in a list,
  -- parsed the text again for every paragraph, and searched a sentence
  -- from its start for every character. Ten seconds is far above what
  -- either takes now, and far below what it took then.
  it "reads two thousand paragraphs under a label in a time that grows with their number" $ do
    let long = "## Milestone 1: Alpha\n\nAcceptance criteria:\n\n" <> T.replicate 2000 "It works well.\n\n"
    timeout 10000000 (evaluate (length (draftsFor long "1"))) `shouldReturn` Just 2000

  it "reads one paragraph of sixteen thousand lines in a time that grows with their number" $ do
    let long = "## Milestone 1: Alpha\n\nDeliverables:\n" <> T.replicate 16000 "a\n"
    -- one criterion of 32,000 characters is past the bound, which leaves the milestone none
    timeout 10000000 (evaluate (length (draftsFor long "1"))) `shouldReturn` Just 0

  it "gives a milestone no criteria, and says why, when one of them runs past the bound" $ do
    let long = "## Milestone 1: Alpha\n\n- **Deliverables:**\n  - A client.\n  - " <> T.replicate 9000 "x" <> "\n"
        reading = readingFor long "1"
    readingCriteria <$> reading `shouldBe` Just []
    fmap (any ("runs past 8000 characters" `T.isInfixOf`) . readingNotes) reading `shouldBe` Just True

draftsFor :: Text -> Text -> [Criterion]
draftsFor text number = maybe [] readingCriteria (readingFor text number)

readingFor :: Text -> Text -> Maybe Reading
readingFor text number = milestoneReading page layout <$> findSection page layout (milestoneOf ("Milestone " <> number))
  where
    page = pageOf text
    layout = layoutOf page

criteriaOf :: Text -> Text -> [Criterion]
criteriaOf = draftsFor

sampleText :: IO Text
sampleText = T.pack <$> readFile "test/fixtures/proposal-table-style.md"

headingStyle :: Text
headingStyle =
  T.unlines
    [ "## Milestone 1: Wallet"
    , "**Deliverables:**"
    , "- A wallet for the Canton Network."
    , "  - It works on MainNet."
    , "- Tiny."
    , ""
    , "**Acceptance Criteria:**"
    , "- The wallet signs a transfer to another account."
    , "  - It does so in under two seconds."
    ]

unlabelled :: Text
unlabelled =
  T.unlines
    [ "## Milestone 1: Wallet"
    , "- The wallet is on npm for every user."
    , "- The tests pass in CI on every commit."
    ]
