module Dfreview.Spec.CriteriaSpec (spec) where

import Control.Exception (evaluate)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Criteria
import Dfreview.Spec.Page (pageOf)
import Dfreview.Spec.Sections
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))
import System.Timeout (timeout)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Criteria" $ do
  text <- runIO sampleText
  it "makes one acceptance criterion per sentence of Milestone 2's Done when cell" $ do
    let criteria = draftsFor text "2"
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

  it "reads eight acceptance criteria from Milestone 1's Done when cell" $ do
    let criteria = draftsFor text "1"
    length criteria `shouldBe` 8
    map criterionId criteria `shouldBe` ["A1", "A2", "A3", "A4", "A5", "A6", "A7", "A8"]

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
    timeout 10000000 (evaluate (length (draftsFor long "1"))) `shouldReturn` Just 1

draftsFor :: Text -> Text -> [Criterion]
draftsFor text number =
  case findSection number (milestoneSections page) of
    Nothing -> []
    Just section -> numberDrafts (sectionDrafts page section)
  where
    page = pageOf text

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
