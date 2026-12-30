module Dfreview.Spec.SectionsSpec (spec) where

import Control.Exception (evaluate)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Find (Found (..), Matched (..), Tie (..), findSection, sectionOf)
import Dfreview.Spec.Page (pageOf)
import Dfreview.Spec.Sections
import Dfreview.Spec.Sections.Listed (listSections)
import Dfreview.Spec.Title (milestoneOf)
import System.Timeout (timeout)
import Test.Hspec

-- | The section that an issue with this title is tied to.
tied :: Text -> Text -> Maybe Found
tied text title = findSection page (layoutOf page) (milestoneOf title)
  where
    page = pageOf text

sectionsOf :: Text -> [Section]
sectionsOf = layoutSections . layoutOf . pageOf

spec :: Spec
spec = describe "Dfreview.Spec.Sections" $ do
  text <- runIO sampleText
  it "reads this grant's three milestone rows, and no funding row" $ do
    map (\s -> (sectionNumber s, sectionTitle s, sectionStart s, sectionStyle s)) (sectionsOf text)
      `shouldBe` [ ("1", "Report Bot on LocalNet", 64, TableRow)
                 , ("2", "Code and UI Review", 65, TableRow)
                 , ("3", "Adoption", 66, TableRow)
                 ]
    fmap (sectionStart . foundSection) (tied text "Milestone 2") `shouldBe` Just 65
    tied text "Milestone 4" `shouldBe` Nothing

  it "reads heading sections and their line ranges, and tells the tracker's headings from others" $
    map (\s -> (sectionNumber s, sectionTitle s, sectionStart s, sectionStyle s)) (sectionsOf headingStyle)
      `shouldBe` [ ("1", "Alpha", 1, TrackerHeading)
                 , ("2", "Beta", 7, TrackerHeading)
                 , ("3", "Gamma", 12, OtherHeading)
                 ]

  it "reads the number of a table's row from the column headed #, where the milestone column has none" $
    map (\s -> (sectionNumber s, sectionTitle s, sectionStart s, sectionStyle s)) (sectionsOf "| # | Milestone | Deliverables |\n|---|---|---|\n| **M1** | Wallet | A wallet. |\n| M2 | Guide | A guide. |\n")
      `shouldBe` [("1", "Wallet", 3, TableRow), ("2", "Guide", 4, TableRow)]

  it "gives a row to each milestone of a range under #, and to the number in the milestone's own cell before one under #" $ do
    let table = T.unlines ["| # | Milestone | Deliverables |", "|---|---|---|", "| 3-4 | App | An app. |", "| 9 | M5: Watch | A watch. |"]
    map (\s -> (sectionNumber s, sectionTitle s)) (sectionsOf table) `shouldBe` [("3", "App"), ("4", "App"), ("5", "Watch")]

  it "takes the items of a numbered list for milestones where words on milestones introduce it and nothing else names one" $ do
    let listed = "The work has the following two milestones:\n\n1. **Wallet** (Part 1)\n   1. A wallet for every user.\n\n2. Guide\n   1. A guide for every user.\n\nEach part has tests.\n"
    map (\s -> (sectionNumber s, sectionTitle s, (sectionStart s, sectionEnd s), sectionStyle s)) (sectionsOf listed)
      `shouldBe` [("1", "Wallet", (3, 5), ListItem), ("2", "Guide", (6, 8), ListItem)]
    fmap (sectionStart . foundSection) (tied listed "Milestone 2: Guide") `shouldBe` Just 6
    map (map sectionStart . sectionsOf) ["## Milestone 1: Wallet\n\n" <> listed, "The work has two parts:\n\n1. Wallet\n   - A wallet.\n"]
      `shouldBe` [[1], []]

  describe "listSections" $ do
    let listed = map (\s -> (sectionNumber s, sectionStart s, sectionEnd s)) . listSections . pageOf
    it "takes what is nested under an item for its section, a heading too, up to the next item or the end of the list" $
      listed "The milestones are:\n\n1) Wallet\n\n   #### Deliverables\n\n   - A wallet.\n2) Guide\n   - A guide.\n## Funding\n"
        `shouldBe` [("1", 3, 7), ("2", 8, 9)]
    it "takes an item with nothing under it for no milestone" $
      listed "The work has these milestones:\n\n1. Wallet\n2. Guide\n" `shouldBe` []
    it "reads ten thousand lines that each lead into a list in a time that grows with their number" $
      timeout 10000000 (evaluate (length (listed (T.replicate 10000 "1. milestones:\n")))) `shouldReturn` Just 0

  it "ties the first of two headings with one number, unless the title says which" $ do
    let twice = "## Milestone 1: One\n\nText.\n\n## Milestone 1: Two\n\nText.\n"
    fmap (\f -> (sectionStart (foundSection f), foundMatched f)) (tied twice "Milestone 1") `shouldBe` Just (1, Number)
    fmap (\f -> (sectionStart (foundSection f), foundMatched f)) (tied twice "Milestone 1: Two")
      `shouldBe` Just (5, NumberAndTitle)

  it "ties the milestone's heading before a row of a table inside it" $ do
    let doc =
          T.unlines
            [ "## Milestone 1: Alpha"
            , ""
            , "| Milestone | Done when |"
            , "|---|---|"
            , "| 1. Alpha | It works. |"
            ]
    length (sectionsOf doc) `shouldBe` 2
    fmap (sectionStyle . foundSection) (tied doc "Milestone 1") `shouldBe` Just TrackerHeading

  it "gives a section to each milestone of a heading that names several" $ do
    let doc = "### Milestone 1-2: Core\n\n- A client.\n\n### Milestone 3: Docs\n\n- A guide.\n"
    map (\s -> (sectionNumber s, sectionNames s, sectionStart s)) (sectionsOf doc)
      `shouldBe` [("1", ["1", "2"], 1), ("2", ["1", "2"], 1), ("3", [], 5)]
    fmap (sectionStart . foundSection) (tied doc "Milestone 2") `shouldBe` Just 1

  it "leaves it a guess when two headings each name the milestone with others" $ do
    let doc = "### Milestone 1-2: Core\n\n- A client.\n\n### Milestone 2-3: Docs\n\n- A guide.\n"
        page = pageOf doc
    case sectionOf page (layoutOf page) (milestoneOf "Milestone 2") of
      Guess sections -> map sectionStart sections `shouldBe` [1, 5]
      other -> expectationFailure (show other)

  it "takes the replacement that an amendment wrote for the milestone's section" $ do
    let doc = "## Milestone 1: Alpha\n\n- The old plan.\n\n## Amendment 1\n\n### Milestone 1: Alpha\n\n- The new plan.\n"
    fmap (\f -> (sectionStart (foundSection f), fmap sectionStart (foundReplaced f))) (tied doc "Milestone 1")
      `shouldBe` Just (7, Just 1)

  it "ties a milestone to a quote where nothing else writes it or an amendment quotes its new text, and not where the page writes it itself" $ do
    let quoted = "> ### Milestone 1: Alpha\n>\n> - A plan in a quote.\n\n"
        written = "### Milestone 1: Alpha\n\n- A plan of the page.\n\n"
    [fmap (sectionStart . foundSection) (tied doc "Milestone 1: Alpha") | doc <- [quoted, written <> "## Amendment 1\n\n" <> quoted, quoted <> written]]
      `shouldBe` [Just 1, Just 7, Just 5]

  it "finds the proposal-wide acceptance section outside the milestone sections" $
    map (\b -> (blockStart b, blockHeading b)) (layoutWide (layoutOf (pageOf text)))
      `shouldBe` [(76, "Acceptance Criteria")]

  it "takes the lines in bold for headings where a page has no heading, or one alone for its title" $ do
    let doc = "**Milestones**\n\n| # | Milestone | Deliverables |\n|---|---|---|\n| M1 | Wallet | A wallet. |\n\n**Acceptance Criteria**\n\n* **M1.** The wallet opens.\n\n**Funding**\n\nIt is paid once.\n"
        wideOf = map (\b -> (blockStart b, blockEnd b)) . layoutWide . layoutOf . pageOf
    map wideOf [doc, "# Wallet\n\n" <> doc, "# Wallet\n\n## Plan\n\n" <> doc] `shouldBe` [[(7, 10)], [(9, 12)], []]

  it "takes a section headed Delivery and Acceptance for a proposal-wide one, and not one whose heading starts with the milestones" $ do
    let wideOf heading = map blockHeading (layoutWide (layoutOf (pageOf ("### Milestone 1: Alpha\n\n- A wallet.\n\n## " <> heading <> "\n\n- The code is public.\n"))))
    map wideOf ["Delivery and Acceptance Model", "4. Delivery & Acceptance"]
      `shouldBe` [["Delivery and Acceptance Model"], ["4. Delivery & Acceptance"]]
    wideOf "Milestones, Deliverables, and Acceptance Criteria" `shouldBe` []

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
