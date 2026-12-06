module Dfreview.Spec.SectionsSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Page (pageOf)
import Dfreview.Spec.Sections
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Sections" $ do
  text <- runIO (pageOf <$> sampleText)
  it "reads this grant's three milestone rows, and no funding row" $ do
    let sections = milestoneSections text
    map (\s -> (sectionNumber s, sectionTitle s, sectionStart s, sectionStyle s)) sections
      `shouldBe` [ ("1", "Report Bot on LocalNet", 64, TableRow)
                 , ("2", "Code and UI Review", 65, TableRow)
                 , ("3", "Adoption", 66, TableRow)
                 ]
    fmap sectionStart (findSection "2" sections) `shouldBe` Just 65
    findSection "4" sections `shouldBe` Nothing

  it "reads heading sections and their line ranges" $ do
    let sections = milestoneSections (pageOf headingStyle)
    map (\s -> (sectionNumber s, sectionTitle s, sectionStart s, sectionEnd s)) sections
      `shouldBe` [("1", "Alpha", 1, 6), ("2", "Beta", 7, 11), ("3", "Gamma", 12, 14)]
    fmap sectionStyle (findSection "2" sections) `shouldBe` Just HeadingSection

  it "ties no section when two headings name one milestone" $
    findSection "1" (milestoneSections (pageOf "## Milestone 1: One\n\nText.\n\n## Milestone 1: Two\n\nText.\n"))
      `shouldBe` Nothing

  it "treats a row inside the milestone's own heading as part of that heading" $ do
    let doc =
          T.unlines
            [ "## Milestone 1: Alpha"
            , ""
            , "| Milestone | Done when |"
            , "|---|---|"
            , "| 1. Alpha | It works. |"
            ]
        sections = milestoneSections (pageOf doc)
    length sections `shouldBe` 2
    fmap sectionStyle (findSection "1" sections) `shouldBe` Just HeadingSection

  it "reads a Deliverables column and a Success criteria column as criteria" $ do
    let table =
          T.unlines
            [ "| Milestone | Deliverables | Success criteria |"
            , "|---|---|---|"
            , "| 2. Beta | A beta for every user. | It works for every user. |"
            ]
        sections = milestoneSections (pageOf table)
    map (\s -> (sectionNumber s, sectionTitle s, length (sectionCells s))) sections
      `shouldBe` [("2", "Beta", 2)]

  it "finds the proposal-wide acceptance section outside the milestone sections" $ do
    let blocks = acceptanceBlocks text (milestoneSections text)
    map (\b -> (blockStart b, blockEnd b, blockTitle b)) blocks
      `shouldBe` [(76, 79, "Acceptance Criteria")]

sampleText :: IO Text
sampleText = T.pack <$> readFile "test/fixtures/proposal-table-style.md"

headingStyle :: Text
headingStyle =
  T.unlines
    [ "## Milestone 1: Alpha"
    , ""
    , "**Deliverables:**"
    , ""
    , "- A wallet for the Canton Network."
    , ""
    , "## Milestone 2 - Beta"
    , ""
    , "**Acceptance Criteria:**"
    , "- The beta is live for every user."
    , ""
    , "## Phase 3: Gamma"
    , ""
    , "- A report of the adoption."
    ]
