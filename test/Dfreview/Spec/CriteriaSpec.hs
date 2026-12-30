module Dfreview.Spec.CriteriaSpec (spec) where

import Control.Exception (evaluate)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Draft (append, draft, draftLines, finish, names, points, wrap)
import Dfreview.Spec.Find (findSection)
import Dfreview.Spec.Labels (isField, isOutOfScope)
import Dfreview.Spec.Milestone (NotJudged (..), Reading (..), bodyReading, milestoneReading, readingCriteria)
import Dfreview.Spec.Page (pageOf)
import Dfreview.Spec.Sections (layoutOf)
import Dfreview.Spec.Title (milestoneOf)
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

  it "reads labelled bullets and joins nested bullets" $ do
    let criteria = criteriaOf headingStyle "1"
    map criterionId criteria `shouldBe` ["D1", "A1"]
    map criterionText criteria
      `shouldBe` [ "A wallet for the Canton Network.; It works on MainNet."
                 , "The wallet signs a transfer to another account.; It does so in under two seconds."
                 ]

  it "takes an item of one short word for a criterion, but no number, no word for nothing and no name of a field" $ do
    textsFor "### Milestone 1: Alpha\n\n**Deliverables:**\n\n- SDK\n- N/A\n- None\n- TBD\n- TBA\n- TBC\n- TODO\n- Vaults" "1" `shouldBe` Just ["SDK", "Vaults"]
    let row field = "| " <> field <> " | 2 |\n"
    textsFor ("### Milestone 1: Alpha\n\n| Deliverable | Month |\n|---|---|\n" <> foldMap row ["1.", "**Estimated Delivery**", "Focus", "Release notes"]) "1"
      `shouldBe` Just ["Release notes"]
    textsFor "### Milestone 1: Alpha\n\n**Deliverables:**\n\n- A wallet for every user.\n\n## Acceptance Criteria\n\n- Audit\n- TBD\n- All code is published." "1"
      `shouldBe` Just ["A wallet for every user.", "Audit", "All code is published."]

  it "keeps on a line of its own each point of a criterion that the milestone is not judged by, also one that wraps onto a second line" $ do
    let doc =
          T.intercalate
            "\n\n"
            [ "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user."
            , "### Milestone 2: Beta\n- **Deliverables:** A wallet for every phone."
            , "## Acceptance Criteria"
            , "- A demo shows:\n  - Token flows; on *LocalNet*,\n    for two parties.\n  - The web UI.\n- The guide is\n  published.\n\n  It covers every step.\n- The code is open source."
            ]
    fmap (map notJudgedText . readingNotJudged) (readingFor doc "1")
      `shouldBe` Just ["A demo shows:\nToken flows; on LocalNet, for two parties.\nThe web UI.", "The guide is published.\nIt covers every step.", "The code is open source."]

  it "keeps each criterion's Markdown beside what a reader sees of it" $ do
    let criteria = criteriaOf "## Milestone 1: CLI\n- The CLI prints `balance` and `owner` for each holding.\n" "1"
    map criterionText criteria `shouldBe` ["The CLI prints balance and owner for each holding."]
    map criterionRaw criteria `shouldBe` [Just "The CLI prints `balance` and `owner` for each holding."]

  it "reads unlabelled bullets as deliverables" $ do
    let criteria = criteriaOf unlabelled "1"
    map criterionId criteria `shouldBe` ["D1", "D2"]
    map criterionKind criteria `shouldBe` [Deliverable, Deliverable]

  it "reads the lists under other titles as deliverables where no label names any, but no payment, nothing out of scope, no words after a title and no list before the first one" $ do
    let titled = "### Milestone 1: Alpha\n\nA library for vaults.\n\n- **Scope:** a library for every team\n\n**Team:** Acme and two partners\n\n**Contracts Library:**\n\n- A vault with two owners\n\n**Payment:**\n\n- Half of it on delivery\n\n**Out of scope:**\n\n- A mobile app for the vault\n\n**Security:**\n\n- An audit of the vault\n\n**Acceptance Criteria:**\n\n- The library passes its tests"
    map criterionId (criteriaOf titled "1") `shouldBe` ["D1", "D2", "A1"]
    textsFor titled "1" `shouldBe` Just ["A vault with two owners", "An audit of the vault", "The library passes its tests"]
    textsFor (titled <> "\n\n**Deliverables:**\n\n- A release of the library") "1"
      `shouldBe` Just ["A release of the library", "The library passes its tests"]

  it "takes a heading and a table for such a title too, and reads no item twice" $ do
    textsFor "### Milestone 1: Alpha\n\n#### Contracts library\n\n- A vault with two owners\n\n#### Acceptance criteria\n\n- The library passes its tests" "1"
      `shouldBe` Just ["A vault with two owners", "The library passes its tests"]
    textsFor "### Milestone 1: Upkeep\n\n| Field | Details |\n|---|---|\n| Team | Acme |\n\nTwo people work on it for a year. This covers:\n\n- Security patches within 7 days\n\n**Acceptance Criteria.** The repository stays green." "1"
      `shouldBe` Just ["Security patches within 7 days", "The repository stays green."]
    textsFor "### Milestone 1: Pages\n\n- **Definition of done:** the pull requests are merged.\n\n**Pull requests submitted for:**\n\n- The layout of each page" "1"
      `shouldBe` Just ["the pull requests are merged.", "The layout of each page"]

  it "takes no item that says what is out of scope for a deliverable" $
    [textsFor ("### Milestone 1: Alpha\n\n**Deliverables:**\n\n- A vault with two owners\n- **" <> label <> ":** a mobile app for the vault") "1" | label <- ["Out of scope", "Out-of-scope", "Not in scope", "Non-goals", "Non goals", "Explicit non-goals"]]
      `shouldBe` replicate 6 (Just ["A vault with two owners"])

  it "goes on with a list after an item of what is out of scope, leaves out what is nested under that item, and keeps such words nested under a deliverable as part of it" $
    [ textsFor ("### Milestone 1: Alpha\n\n**Deliverables:**\n\n- A vault with two owners\n" <> excluded <> "\n- A guide for every user") "1"
    | excluded <- ["- **Out of scope:** a mobile app", "- **Out of scope:**\n  - a mobile app", "  - **Out of scope:** a mobile app"]
    ]
      `shouldBe` [ Just ["A vault with two owners", "A guide for every user"]
                 , Just ["A vault with two owners", "A guide for every user"]
                 , Just ["A vault with two owners; Out of scope: a mobile app", "A guide for every user"]
                 ]

  it "leaves out an item that says what the milestone depends on, and reads the deliverables after it" $ do
    textsFor "### Milestone 1: Alpha\n\n**Deliverables:**\n\n1. **Depends on:** the audit of the standard\n2. A vault with two owners\n\n**Acceptance criteria:**\n\n- The vault passes its tests" "1"
      `shouldBe` Just ["A vault with two owners", "The vault passes its tests"]
    -- also in a list under no label
    textsFor "### Milestone 1: Alpha\n\n1. **Depends on:** the audit of the standard\n2. A vault with two owners" "1"
      `shouldBe` Just ["A vault with two owners"]

  it "makes no deliverable of a list under another title in an issue's body, which may hold the evidence of a delivery, and without labels reads the list of its milestone alone" $ do
    let bodyTexts = map criterionText . readingCriteria . bodyReading . pageOf
    bodyTexts "Milestone 2 is delivered.\n\n### Acceptance criteria\n\n- The wallet signs a transfer\n\n### Evidence\n\n- Demo: https://acme.example/demo\n\n### How to verify\n\n1. Clone the repository\n2. Run the tests"
      `shouldBe` ["The wallet signs a transfer"]
    bodyTexts "### Milestone 1: Alpha\n\n- A vault with two owners\n\n### Background\n\n- An earlier grant paid for the design" `shouldBe` ["A vault with two owners"]

  it "makes no deliverable of a list under a heading of risks or the like, also when the list has a title of its own or follows a table" $
    [ textsFor ("### Milestone 1: Alpha\n\n#### Contracts library\n\n- A vault with two owners\n\n#### Risks\n\n" <> title <> "\n\n- The standard may change\n\n#### Acceptance criteria\n\n- The library passes its tests") "1"
    | title <- ["**Technical:**", "| Risk | Owner |\n|---|---|\n| A new standard | The team |"]
    ]
      `shouldBe` replicate 2 (Just ["A vault with two owners", "The library passes its tests"])

  it "reads the list under a title after acceptance criteria that are a paragraph" $
    textsFor "### Milestone 1: Upkeep\n\n**Acceptance Criteria:**\n\nThe repository stays green.\n\n**Maintenance covers:**\n\n- Security patches within 7 days" "1"
      `shouldBe` Just ["Security patches within 7 days", "The repository stays green."]

  it "takes bold words without a colon for such a title too" $
    textsFor "### Milestone 1: Alpha\n\n**Contracts Library**\n\n- A vault with two owners\n\n**Acceptance Criteria**\n\n- The library passes its tests" "1"
      `shouldBe` Just ["A vault with two owners", "The library passes its tests"]

  it "joins the description, the scope or the details of a table's row to its deliverable, also two of them, and makes no criterion of one in a table of payments" $ do
    let release header = "| Milestone; Deadline | Deliverable | Requested Funding (CC) | " <> header <> " |\n|---|---|---|---|\n| 1.1; Approval + 3 months | Localnet initial release | 1,000,000 | Command line utility and API |"
        payments = "## Milestone 1: Alpha\n- **Deliverables:** A wallet for every user.\n\n## Funding\n\n| Milestone | Description | Amount |\n|---|---|---|\n| Milestone 1 | The wallet on MainNet | 100,000 CC |"
    [textsFor (release header) "1.1" | header <- ["Description", "Scope of work", "Details"]]
      `shouldBe` replicate 3 (Just ["Localnet initial release; Command line utility and API"])
    [textsFor (release header) "1.1" | header <- ["Scope and budget", "Notes"]]
      `shouldBe` replicate 2 (Just ["Localnet initial release"])
    textsFor "| Milestone | Deliverable | Description | Details |\n|---|---|---|---|\n| 1 | A client library | Typed calls. | On npm. |" "1"
      `shouldBe` Just ["A client library; Typed calls; On npm"]
    -- a second column of deliverables, whose own words are not joined to it
    textsFor (release "Description of the deliverable") "1.1"
      `shouldBe` Just ["Localnet initial release", "Command line utility and API"]
    textsFor payments "1" `shouldBe` Just ["A wallet for every user."]

  it "joins the parts of a row's description to the last deliverable of its cell, each without its full stop, but no empty one and no dash, and none to its acceptance criterion" $ do
    let row deliverables description =
          T.unlines ["| Milestone | Deliverables | Acceptance | Description |", "|---|---|---|---|", "| 1 | " <> deliverables <> " | Every call has a test. | " <> description <> " |"]
    textsFor (row "A client library. A local server." "- Typed calls.<br>- Both on npm.") "1"
      `shouldBe` Just ["A client library.", "A local server; Typed calls; Both on npm", "Every call has a test."]
    [textsFor (row "A client library." description) "1" | description <- ["", "-"]]
      `shouldBe` replicate 2 (Just ["A client library.", "Every call has a test."])
    textsFor (row "" "A client library on npm.") "1" `shouldBe` Just ["Every call has a test."]

  it "takes what is nested under a milestone in a numbered list for its deliverables, with its wrapped lines and what is nested deeper" $
    map
      (textsFor "The work has these milestones:\n\n1. **Wallet**\n   1. A wallet for\n every user.\n   2. A guide.\n      - With pictures.\n2. **Phone**\n   - A wallet for every phone.\n")
      ["1", "2"]
      `shouldBe` [Just ["A wallet for every user.", "A guide.; With pictures."], Just ["A wallet for every phone."]]

  it "reads a milestone that an amendment quotes, also from a quote inside a quote" $ do
    let quoted mark = T.unlines (map (mark <>) ["## Milestone 1: Alpha", "", "**Deliverables:**", "", "- A wallet for every user.", "  - With a guide."])
    [textsFor (quoted mark) "1" | mark <- ["> ", ">", "> > "]] `shouldBe` replicate 3 (Just ["A wallet for every user.; With a guide."])

  it "keeps the sign >= that a line starts with" $
    textsFor "## Milestone 1: Alpha\n\n**Deliverables:**\n\n- The service has an uptime of\n>= 99.9% over 30 days.\n" "1"
      `shouldBe` Just ["The service has an uptime of >= 99.9% over 30 days."]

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

  -- The acceptance heading stands above the milestones' level. At their
  -- level it would be part of the last milestone's section.
  it "counts the proposal-wide lines that a milestone is judged by as part of its text" $ do
    let doc =
          T.unlines
            [ "### Milestone 1: Alpha"
            , "- **Deliverables:** A wallet for every user."
            , ""
            , "### Milestone 2: Beta"
            , "- **Deliverables:** A beta for every user."
            , ""
            , "## Acceptance Criteria"
            , ""
            , "- **Milestone 2:** the fix example/repo#12 is released."
            , "- All code is published under Apache 2.0."
            ]
    -- Milestone 2 is the last: its own entry, and the criterion of the whole grant
    fmap readingParts (readingFor doc "2") `shouldBe` Just [(9, 9), (10, 10)]
    textsFor doc "2"
      `shouldBe` Just ["A beta for every user.", "the fix example/repo#12 is released.", "All code is published under Apache 2.0."]
    fmap readingParts (readingFor doc "1") `shouldBe` Just []

  -- Other bold words are a label only up to sixty characters, and this
  -- label is longer.
  it "reads no criteria from a list that a label says was shipped before the proposal" $ do
    let doc =
          T.unlines
            [ "### Milestone 1: Alpha"
            , "- **Deliverables:** A wallet for every user."
            , ""
            , "### Milestone 2: Beta"
            , "- **Deliverables:** A beta for every user."
            , ""
            , "## Acceptance Criteria"
            , ""
            , "- All code is published under Apache 2.0."
            , ""
            , "**Already shipped as v0.1 (live at proposal submission; it will be replaced by this MVP):**"
            , ""
            , "- A local Canton runtime that starts with one command."
            ]
    textsFor doc "2"
      `shouldBe` Just ["A beta for every user.", "All code is published under Apache 2.0."]

  it "reads no criteria from a list under a long label of prior work with its colon after the bold marks" $ do
    let doc =
          T.unlines
            [ "## Milestone 1: Alpha"
            , "- **Deliverables:**"
            , "  - A client library for the explorer."
            , ""
            , "**Already shipped as v0.1 (live at proposal submission; it will be replaced by this MVP)**:"
            , ""
            , "- A local Canton runtime that starts with one command."
            ]
    textsFor doc "1"
      `shouldBe` Just ["A client library for the explorer."]

  -- In the proposal-wide section only a closing label ends the list. In a
  -- milestone's own section any label with a colon on a line of its own does.
  it "reads no criteria from a list under a short label of prior work, in each wording, with its colon inside or after the bold marks" $ do
    let wordings = ["Already shipped", "Already built", "Already live", "Already delivered", "Prior work", "Previously delivered"]
        labels = ["**" <> wording <> end | wording <- wordings, end <- [":**", "**:"]]
    [(label, textsFor (acceptanceWith label) "1") | label <- labels]
      `shouldBe` [(label, Just ["A wallet for every user.", "All code is published under Apache 2.0."]) | label <- labels]

  it "ends a list of deliverables at an item that is a label of prior work and is the first after the list's own label to stand level with it" $ do
    let doc deliverables = T.unlines (["## Milestone 1: Alpha"] <> deliverables <> ["- **Already shipped:** a local Canton runtime.", "  - It starts with one command."])
    textsFor (doc ["- **Deliverables:**", "  - A client library for the explorer."]) "1"
      `shouldBe` Just ["A client library for the explorer."]
    textsFor (doc ["- **Deliverables:** A wallet for every user."]) "1"
      `shouldBe` Just ["A wallet for every user."]

  it "reads an item of a list of criteria that is a label of prior work, and the items after it, wherever it stands in the list" $ do
    let doc deliverables = T.unlines ("## Milestone 1: Alpha" : deliverables)
        shipped = "**Already shipped:** a local Canton runtime."
    textsFor (doc ["- **Deliverables:**", "  - " <> shipped, "  - A wallet for every user."]) "1"
      `shouldBe` Just ["Already shipped: a local Canton runtime.", "A wallet for every user."]
    textsFor (doc ["- **Deliverables:**", "  - A client library for the explorer.", "  - " <> shipped, "  - A wallet for every user."]) "1"
      `shouldBe` Just ["A client library for the explorer.", "Already shipped: a local Canton runtime.", "A wallet for every user."]
    -- nested under an item, it is detail of that item
    textsFor (doc ["- **Deliverables:**", "  - A client library for the explorer.", "    - " <> shipped, "  - A wallet for every user."]) "1"
      `shouldBe` Just ["A client library for the explorer.; Already shipped: a local Canton runtime.", "A wallet for every user."]
    -- under a label on a line of its own
    textsFor (doc ["**Deliverables:**", "- " <> shipped, "- A wallet for every user."]) "1"
      `shouldBe` Just ["Already shipped: a local Canton runtime.", "A wallet for every user."]
    -- in a list that stands level with its label
    textsFor (doc ["- **Deliverables:** A client library for the explorer.", "- A wallet for every user.", "- " <> shipped, "- An explorer for every update."]) "1"
      `shouldBe` Just ["A client library for the explorer.", "A wallet for every user.", "Already shipped: a local Canton runtime.", "An explorer for every update."]
    -- in the list of the proposal-wide acceptance section
    textsFor (acceptanceWith ("- " <> shipped)) "1"
      `shouldBe` Just ["A wallet for every user.", "All code is published under Apache 2.0.", "Already shipped: a local Canton runtime.", "A local Canton runtime that starts with one command."]

  it "reads no criteria from a list under a heading of work done before the proposal" $
    textsFor (acceptanceWith "### Prior work") "1"
      `shouldBe` Just ["A wallet for every user.", "All code is published under Apache 2.0."]

  it "reads the list under a label that only starts with the letters of prior work, and under words of prior work without a colon" $ do
    let criteria = Just ["A wallet for every user.", "All code is published under Apache 2.0.", "A local Canton runtime that starts with one command."]
    textsFor (acceptanceWith "**Prior workshops:**") "1" `shouldBe` criteria
    textsFor (acceptanceWith "**Already shipped**") "1" `shouldBe` criteria

  it "reads no deliverable from a plain list at an item or under a heading of work done before the proposal" $ do
    let doc prior = T.unlines (["## Milestone 1: Alpha", "- A client library for the explorer."] <> prior)
    textsFor (doc ["- **Already shipped:** a local Canton runtime.", "  - It starts with one command.", "- A wallet for every user."]) "1"
      `shouldBe` Just ["A client library for the explorer.", "A wallet for every user."]
    textsFor (doc ["- **Already shipped as v0.1 (live at proposal submission; it will be replaced by this MVP):** a local Canton runtime."]) "1"
      `shouldBe` Just ["A client library for the explorer."]
    textsFor (doc ["", "#### Already shipped", "", "- A local Canton runtime that starts with one command."]) "1"
      `shouldBe` Just ["A client library for the explorer."]

  -- With a label in it, the section would count as a list, and its prose
  -- would give no criteria.
  it "reads a paragraph that starts with long bold words of prior work but has no colon as a criterion" $ do
    let doc =
          T.unlines
            [ "### Milestone 1: Alpha"
            , "- **Deliverables:** A wallet for every user."
            , ""
            , "## Acceptance Criteria"
            , ""
            , "**Already live on DevNet, the explorer moves to MainNet with full indexing** of every update."
            ]
    textsFor doc "1"
      `shouldBe` Just ["A wallet for every user.", "Already live on DevNet, the explorer moves to MainNet with full indexing of every update."]

  it "reads a bold item that starts with words of prior work but has no colon as an item, long or short" $ do
    let doc =
          T.unlines
            [ "## Milestone 1: Alpha"
            , "- **Deliverables:**"
            , "  - **Already live on DevNet, the explorer moves to MainNet with full indexing** of every update."
            , "  - **Already live** on TestNet, the indexer moves to MainNet."
            , "  - A client library for the explorer."
            ]
    textsFor doc "1"
      `shouldBe` Just
        [ "Already live on DevNet, the explorer moves to MainNet with full indexing of every update."
        , "Already live on TestNet, the indexer moves to MainNet."
        , "A client library for the explorer."
        ]

  -- The first criteria label is nested under an item, so the list is read
  -- as a plain list.
  it "reads an item of a plain list that starts with words of prior work but has no colon as a deliverable" $ do
    let doc =
          T.unlines
            [ "## Milestone 1: Alpha"
            , "- **Already live** on TestNet, the indexer moves to MainNet."
            , "  - **Acceptance:** the indexer serves every MainNet update."
            , "- A client library for the explorer."
            ]
    textsFor doc "1"
      `shouldBe` Just
        [ "Already live on TestNet, the indexer moves to MainNet."
        , "A client library for the explorer."
        , "the indexer serves every MainNet update."
        ]

  it "reads a line that wraps onto an item of a plain list and starts with bold words of prior work without a colon as part of that item" $ do
    let doc =
          T.unlines
            [ "## Milestone 1: Alpha"
            , "- The indexer, which is"
            , "**already live** on TestNet, moves to MainNet."
            , "  - **Acceptance:** the indexer serves every MainNet update."
            ]
    textsFor doc "1"
      `shouldBe` Just
        [ "The indexer, which is already live on TestNet, moves to MainNet."
        , "the indexer serves every MainNet update."
        ]

  it "keeps the paragraphs of a milestone's section that stand outside its lists, and makes no criterion of them" $ do
    let doc =
          T.intercalate
            "\n\n"
            [ "## Milestone 1: Alpha"
            , "**A new user** can run the wallet\nfrom its documentation alone.\nEstimated Delivery: 3 weeks"
            , "**Deliverables**"
            , "**The Wallet**\n- A wallet for every user."
            , "With each release, the team ships:\n- A guide for every user."
            , "**Acceptance Criteria**"
            , "The wallet signs a transfer."
            , "**Funding**"
            , "- Half of it at the start,\nas the Fund pays it."
            , "  The rest at the end."
            , "![A drawing](drawing.png)"
            , "**Timeline:**"
            , "The audit comes after the release."
            , "#### Payment"
            , "The team asks for it upon acceptance."
            ]
    textsFor doc "1" `shouldBe` Just ["A wallet for every user.", "A guide for every user.", "The wallet signs a transfer."]
    outsideFor doc "1" `shouldBe` Just "A new user can run the wallet from its documentation alone."
    -- a heading over the section says nothing of what is in it, and a section may have no heading over it and no list
    map (`outsideFor` "1") ["## Timeline\n\n**Milestone 1: Alpha**\n\nA new user can run the wallet.\n\n- A wallet for every user.", "**Milestone 1: Alpha**\n\nA new user can run the wallet."]
      `shouldBe` replicate 2 (Just "A new user can run the wallet.")
    -- nor does the text under a heading of amounts that stands right under the section's own
    outsideFor "## Milestone 1: Alpha\n#### Payment\n\nThe team asks for it upon acceptance." "1" `shouldBe` Nothing
    -- a label of a date with the date after it, and a label of another kind, say nothing of the paragraph under them
    [outsideFor ("## Milestone 1: Alpha\n\n" <> label <> "\n\nA new user can run the wallet.") "1" | label <- ["**Timeline:** Month 2", "**User stories:**"]]
      `shouldBe` replicate 2 (Just "A new user can run the wallet.")

  it "keeps a paragraph of the proposal-wide section for the milestones it names, or for the one whose entry it stands in" $ do
    let doc =
          T.intercalate
            "\n\n"
            [ "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user."
            , "### Milestone 2: Beta\n- **Deliverables:** A wallet for every phone."
            , "### Milestone 3: Gamma\n- **Deliverables:** A guide for every user."
            , "## Acceptance Criteria"
            , "- All code is published under Apache 2.0."
            , "If the standard changes before Milestone 2 or 3, its intent counts."
            , "The audit is public."
            , "### Milestone 3"
            , "- The guide covers every command."
            , "The guide goes on from the one of Milestone 1."
            ]
        intent = "If the standard changes before Milestone 2 or 3, its intent counts."
    map (outsideFor doc) ["1", "2", "3"]
      `shouldBe` [Nothing, Just intent, Just (intent <> " The guide goes on from the one of Milestone 1.")]

  it "judges each milestone by the list of a Delivery and Acceptance section that says when a milestone is delivered" $ do
    let doc =
          T.intercalate
            "\n\n"
            [ "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user."
            , "### Milestone 2: Beta\n- **Deliverables:** A wallet for every phone."
            , "## Delivery and Acceptance Model"
            , "A milestone is considered delivered when:"
            , "- CI checks pass on the accepted pull requests.\n- M1 and M2 (100,000 CC) pay on delivery acceptance."
            ]
    map (textsFor doc) ["1", "2"]
      `shouldBe` [Just ["A wallet for every " <> who <> ".", "CI checks pass on the accepted pull requests."] | who <- ["user", "phone"]]

  it "judges each milestone by every item of the list under words on each milestone" $
    textsFor "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user.\n\n### Milestone 2: Beta\n- **Deliverables:** A wallet for every phone.\n\n## Acceptance Criteria\n\nEach milestone is delivered when:\n\n- All code is published under Apache 2.0.\n- An audit report is published." "1"
      `shouldBe` Just ["A wallet for every user.", "All code is published under Apache 2.0.", "An audit report is published."]

  it "judges each milestone by the lists with titles that a sentence on each milestone leads into with a colon, but for a list whose title names another milestone" $ do
    let doc lead =
          T.intercalate
            "\n\n"
            [ "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user."
            , "### Milestone 2: Beta\n- **Deliverables:** A wallet for every phone."
            , "## Acceptance Criteria"
            , lead
            , "**Code:**\n\n- All code is published under Apache 2.0."
            , "**Adoption (Milestone 2):**\n\n- Two teams use the wallet."
            , "**Security:**\n\n- An audit report is published."
            ]
        shared = ["All code is published under Apache 2.0.", "An audit report is published."]
    map (textsFor (doc "The committee will evaluate the completion\nof each milestone\nbased on:")) ["1", "2"]
      `shouldBe` [Just ("A wallet for every user." : shared), Just (["A wallet for every phone.", "Two teams use the wallet."] <> shared)]
    textsFor (doc "Each milestone is accepted when:\n\n**Tests:** Every call has a test.") "1"
      `shouldBe` Just (["A wallet for every user.", "Tests: Every call has a test."] <> shared)
    -- a sentence without a colon leads into no list, nor does one that goes on after it
    [textsFor (doc lead) "1" | lead <- ["Each milestone can be evaluated on its own.", "Each milestone is judged on two grounds:\nthe code and the tests."]]
      `shouldBe` replicate 2 (Just ["A wallet for every user."])

  it "sets a paragraph for every milestone when its first sentence is on each milestone and ends in \"the following\"" $ do
    let doc paragraph =
          T.intercalate
            "\n\n"
            [ "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user."
            , "### Milestone 2: Beta\n- **Deliverables:** A wallet for every phone."
            , "## Acceptance Criteria"
            , paragraph
            ]
        lead = "The committee judges each milestone on the following."
        sentences = "All code is published under Apache 2.0. An audit report is published."
        first paragraph = textsFor (doc paragraph) "1"
    [first (lead <> between <> sentences) | between <- [" ", "\n"]]
      `shouldBe` replicate 2 (Just ["A wallet for every user.", "All code is published under Apache 2.0.", "An audit report is published."])
    -- also those far down in a long paragraph
    fmap length (first (T.unlines (lead : replicate 9 "Every call has a test."))) `shouldBe` Just 10
    -- what follows a colon is part of that sentence, and the next one is set for every milestone too
    first ("The committee judges each milestone on the following: " <> sentences)
      `shouldBe` Just ["A wallet for every user.", "The committee judges each milestone on the following: All code is published under Apache 2.0.", "An audit report is published."]
    -- a full stop inside the first sentence does not end it
    first ("The committee judges each milestone of CIP-0127 v1.0 on the following. " <> sentences)
      `shouldBe` Just ["A wallet for every user.", "All code is published under Apache 2.0.", "An audit report is published."]
    -- otherwise they stay with the last milestone
    map first [lead <> "\n\n" <> sentences, "The code is ready. " <> lead <> " " <> sentences, "Each milestone is paid on its own. " <> sentences, "The committee judges the grant on the following. " <> sentences]
      `shouldBe` replicate 4 (Just ["A wallet for every user."])

  it "lets a sentence on some milestones hold for the lists with titles under it, until the next heading or until the words over a list name another milestone" $ do
    let doc parts =
          T.intercalate "\n\n" $
            [ "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user."
            , "### Milestone 2: Beta\n- **Deliverables:** A wallet for every phone."
            , "### Milestone 3: Gamma\n- **Deliverables:** A guide for every user."
            , "## Acceptance Criteria"
            ]
              <> parts
        -- what each milestone is judged by beside its own deliverable
        shared parts = [maybe [] (drop 1) (textsFor (doc parts) number) | number <- ["1", "2", "3"]]
        published = "All code is published under Apache 2.0."
        code = "**Code:**\n\n- " <> published
    shared ["Milestones 1 and 2 are accepted when:", code, "**Adoption (Milestone 2):**\n\n- Two teams use the wallet.", "**Security:**\n\n- An audit report is published."]
      `shouldBe` [[published, "An audit report is published."], [published, "Two teams use the wallet.", "An audit report is published."], []]
    [shared ["Milestone 1 is accepted when:", code, others <> " accepted when:\n\n- Every call has a test.", "**Adoption:**\n\n- Two teams use the wallet."] | others <- ["Milestone 2 is", "Milestones 1 and 2 are", "Each milestone is"]]
      `shouldBe` [ [[published], ["Every call has a test."], ["Two teams use the wallet."]]
                 , [[published, "Every call has a test."], ["Every call has a test."], ["Two teams use the wallet."]]
                 , [[published, "Every call has a test."], ["Every call has a test."], ["Every call has a test.", "Two teams use the wallet."]]
                 ]
    -- a rule does not end it, and the next heading does
    shared ["Milestones 1 and 2 are accepted when:", code, "---", "**Security:**\n\n- An audit report is published.", "### Adoption", "**Mainnet:**\n\n- Two teams use the wallet."]
      `shouldBe` [[published, "An audit report is published."], [published, "An audit report is published."], ["Two teams use the wallet."]]
    -- a line that goes on with an item is no such sentence, and a paragraph after the list is one
    [ shared ["Milestone 1 is accepted when:\n\n- Every call has a test" <> more <> "\n- " <> published]
      | more <- [", to which\n  Milestone 2 adds more.", ".\n\n  Milestone 2 adds more.", ".\n\nMilestone 2 is accepted when"]
      ]
      `shouldBe` [ [["Every call has a test, to which Milestone 2 adds more.", published], [], []]
                 , [[published], ["Every call has a test.; Milestone 2 adds more."], []]
                 , [["Every call has a test."], [published], []]
                 ]
    -- only the paragraph right before a list or a line with a label holds for it
    shared ["Milestone 1 comes first.\n\nMilestone 2 is accepted when\n- " <> published]
      `shouldBe` [[], [published], []]
    shared ["Milestone 1 is accepted on two grounds\n**Tests:** Every call has a test.\n- " <> published]
      `shouldBe` [["Tests: Every call has a test.", published], [], []]
    -- after the words on another milestone, those of the heading hold again
    shared ["### Each milestone", "Milestone 1 is accepted when:", code, "Milestone 2 is accepted when:\n\n- Every call has a test.", "**Adoption:**\n\n- Two teams use the wallet."]
      `shouldBe` [[published, "Two teams use the wallet."], ["Every call has a test.", "Two teams use the wallet."], ["Two teams use the wallet."]]

  it "reads the list under a label Delivery and Acceptance in the milestone's own section as its acceptance criteria" $
    [textsFor ("### Milestone 1: Alpha\n\n**Deliverables:**\n\n- A wallet for every user.\n\n**" <> label <> ":**\n\n- CI checks pass on the accepted pull requests.") "1" | label <- ["Delivery and Acceptance", "Delivery & Acceptance"]]
      `shouldBe` replicate 2 (Just ["A wallet for every user.", "CI checks pass on the accepted pull requests."])

  it "keeps a paragraph once where the milestone's section is in the proposal-wide one, and only its own where an amendment replaced the section" $ do
    outsideFor "## Acceptance Criteria\n\n### Milestone 1: Alpha\n\nA new user can run the wallet.\n\n- The wallet signs a transfer." "1"
      `shouldBe` Just "A new user can run the wallet."
    let amended =
          T.intercalate
            "\n\n"
            [ "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user."
            , "## Acceptance Criteria\n- All code is published under Apache 2.0."
            , "After Milestone 1 the team shows the wallet to every user."
            , "## Amendment 1"
            , "### Milestone 1: Alpha"
            , "The wallet is a web page now."
            , "- **Deliverables:** A web wallet for every user."
            ]
    outsideFor amended "1" `shouldBe` Just "The wallet is a web page now."

  describe "isField" $
    it "knows the name of a field, also with the word delivery or date after it, and no longer text that starts with one" $
      filter isField ["Focus", "Estimated Delivery", "Due date", "Notes:", "Release notes", "SDK"]
        `shouldBe` ["Focus", "Estimated Delivery", "Due date", "Notes:"]

  describe "isOutOfScope" $
    it "knows a label of what is out of scope or of what the work depends on, also with words after it, and no label of the scope and no name of a field" $
      filter isOutOfScope ["Out of scope", "Out-of-scope for this milestone", "Explicit Non-Goals", "Non goals", "Depends on", "Scope", "Focus"]
        `shouldBe` ["Out of scope", "Out-of-scope for this milestone", "Explicit Non-Goals", "Non goals", "Depends on"]

  describe "draftLines" $
    it "gives each line that a draft takes, with those of the items nested under it" $
      draftLines [append "; " "Token flows" 4 (draft Acceptance "A demo shows:" 2), draft Deliverable "A web page" 7]
        `shouldBe` Set.fromList [2, 3, 4, 7]

  describe "names" $
    it "takes a text with a word of three letters in any script, and no number, no amount, no word for nothing and no field's name" $
      filter names ["SDK", "Πορτοφόλι", "1.", "N/A", "300,000 CC", "None", "TBD", "", "Estimated Delivery"]
        `shouldBe` ["SDK", "Πορτοφόλι"]

  describe "points" $
    it "gives a draft with nothing under it as its one point, and else its own words and each item nested under it, with the line that the item wraps onto" $ do
      let demo = draft Acceptance "A demo shows:" 1
          flows = wrap " " "for *two* parties." 3 (append " " "Token flows" 2 demo)
      map (points . finish) [demo, append "; " "The web UI." 4 flows]
        `shouldBe` [["A demo shows:"], ["A demo shows:", "Token flows for two parties.", "The web UI."]]

draftsFor :: Text -> Text -> [Criterion]
draftsFor text number = maybe [] readingCriteria (readingFor text number)

-- | The texts of a milestone's criteria, by its number.
textsFor :: Text -> Text -> Maybe [Text]
textsFor text number = map criterionText . readingCriteria <$> readingFor text number

-- | What a proposal says of a milestone outside its lists.
outsideFor :: Text -> Text -> Maybe Text
outsideFor text number = readingOutside =<< readingFor text number

-- | A proposal whose acceptance section has one criterion, then this line,
-- then a list of one more item.
acceptanceWith :: Text -> Text
acceptanceWith line =
  T.unlines
    [ "### Milestone 1: Alpha"
    , "- **Deliverables:** A wallet for every user."
    , ""
    , "## Acceptance Criteria"
    , ""
    , "- All code is published under Apache 2.0."
    , ""
    , line
    , ""
    , "- A local Canton runtime that starts with one command."
    ]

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
