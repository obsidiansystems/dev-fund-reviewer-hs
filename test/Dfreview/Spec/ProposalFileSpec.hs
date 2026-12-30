module Dfreview.Spec.ProposalFileSpec (spec) where

import Data.Aeson (eitherDecodeStrict)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Dfreview.Spec.Proposal.File
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Proposal.File" $ do
  text <- runIO sampleText
  let orgTable = "| Field | Value |\n| :---- | :---- |\n| Org | Acme Labs |\n"
  it "reads the champion and the organization in the table of fields of this grant's proposal" $ do
    championLines text `shouldBe` ["Shaul Kfir, Digital Asset"]
    organizationLine text `shouldBe` Just "Obsidian Systems and FTP"

  it "reads the organization under Org in a table row and under Organisation on a line" $ do
    organizationLine orgTable `shouldBe` Just "Acme Labs"
    organizationLine "**Organisation:** Acme Labs" `shouldBe` Just "Acme Labs"

  it "takes the first organization a proposal states, whichever label it has" $
    organizationLine (orgTable <> "\n**Organization:** Beta Works\n") `shouldBe` Just "Acme Labs"

  it "takes the author for the organization of a proposal that has no such field" $ do
    organizationLine "**Author:** Acme Labs GmbH  \n**Status:** Draft\n" `shouldBe` Just "Acme Labs GmbH"
    organizationLine "* **Authors**: Acme Labs - Alice (Product), Bob Dev\n" `shouldBe` Just "Acme Labs - Alice (Product), Bob Dev"
    organizationLine "**Author:** Acme Labs\n\n**Organization:**\n" `shouldBe` Just "Acme Labs"
    organizationLine ("**Author:** alice-dev\n\n" <> orgTable) `shouldBe` Just "Acme Labs"

  it "names no organization for a proposal that names none" $
    organizationLine "**Champion:** Alice Dev\n\n**Organization:**\n" `shouldBe` Nothing

  -- A co-champion who reviews a delivery reviews it as a champion, so both
  -- lines name champions: a proposal that names them apart must not read as
  -- naming nobody but the first.
  it "names a proposal's co-champions among its champions" $ do
    championLines
      ( T.unlines
          [ "- **Champion:** Akshay Sinha, Alpend ([@akshaysinha100](https://github.com/akshaysinha100))"
          , "- **Co-Champions:** Tobias von Vignau, Digital Asset ([@VinyoDA](https://github.com/VinyoDA))"
          ]
      )
      `shouldBe` [ "Akshay Sinha, Alpend (@akshaysinha100)"
                 , "Tobias von Vignau, Digital Asset (@VinyoDA)"
                 ]

  it "names the champions in the order of the proposal, whichever label each has" $
    championLines "**Co-Champion:** Bob Dev\n\n**Champion:** Alice Dev\n" `shouldBe` ["Bob Dev", "Alice Dev"]

  it "reads the plural Champions field of the pull request template, and gives one line when two fields agree" $ do
    championLines "**Champions:** Akshay Sinha ([@akshaysinha100](https://github.com/akshaysinha100)), Tobias von Vignau ([@VinyoDA](https://github.com/VinyoDA))\n\n"
      `shouldBe` ["Akshay Sinha (@akshaysinha100), Tobias von Vignau (@VinyoDA)"]
    championLines "**Champion:** Shaul Kfir, Digital Asset\n\n**Champions:** Shaul Kfir, Digital Asset\n"
      `shouldBe` ["Shaul Kfir, Digital Asset"]

  it "names no champion for a proposal that names none" $ do
    championLines "**Champion:**\n\n**Organization:** Obsidian Systems and FTP\n" `shouldBe` []

  -- An amended proposal states the field twice: a table row with names and no
  -- logins, and prose lines with the logins. Every place it is stated is read,
  -- or a champion named in only one of the two is lost.
  it "keeps every champion when a proposal states the field twice" $ do
    case championLines amendedShape of
      [] -> expectationFailure "the amended shape named no champion"
      stated -> do
        any ("@akshaysinha100" `T.isInfixOf`) stated `shouldBe` True
        any ("@VinyoDA" `T.isInfixOf`) stated `shouldBe` True

  -- An amendment that renames a proposal takes the path the proposal PR named
  -- with it, so the record is read at the new path: the commit that took the
  -- old path away is the one that says where the file went.
  it "follows a proposal file to the path a commit renamed it to" $ do
    case eitherDecodeStrict (encodeUtf8 commitWithRename) of
      Left why -> expectationFailure ("the commit did not parse: " <> why)
      Right (CommitFiles files) -> do
        renamedTo files "proposals/decentralization-manager-phase-2.md"
          `shouldBe` Just "proposals/2026-07-BitSafe-decentralization-manager-phase-2.md"
        renamedTo files "proposals/untouched.md" `shouldBe` Nothing

  it "keeps the proposal Markdown files and leaves templates, readmes and other files out" $
    proposalFiles
      [ PullFile "proposals/a.md" "modified"
      , PullFile "README.md" "modified"
      , PullFile "proposals/_template.md" "added"
      , PullFile "rfps/b.md" "modified"
      , PullFile "proposals/c.txt" "added"
      , PullFile "proposals/removed.md" "removed"
      ]
      `shouldBe` ["proposals/a.md", "rfps/b.md"]

  it "tries a file the PR adds before one it modifies" $
    proposalFiles
      [ PullFile "proposals/parked.md" "added"
      , PullFile "proposals/edited.md" "modified"
      ]
      `shouldBe` ["proposals/parked.md", "proposals/edited.md"]

sampleText :: IO Text
sampleText = T.pack <$> readFile "test/fixtures/proposal-table-style.md"

-- | A proposal amended in place: the field in its table of fields with names
-- only, and in its prose with the logins, as the BitSafe amendment has it.
amendedShape :: Text
amendedShape =
  T.unlines
    [ "| Field | Details |"
    , "| :---- | :---- |"
    , "| **Champion** | Akshay Sinha, Alpend (co-champion: Tobias von Vignau, Digital Asset) |"
    , ""
    , "- **Champion:** Akshay Sinha, Alpend ([@akshaysinha100](https://github.com/akshaysinha100))"
    , "- **Co-Champions:** Tobias von Vignau, Digital Asset ([@VinyoDA](https://github.com/VinyoDA))"
    ]

-- | The shape of GitHub's read of the commit that renamed the BitSafe phase 2
-- proposal: the renamed file with the path it had before, and one file the
-- commit only edited.
commitWithRename :: Text
commitWithRename =
  T.unlines
    [ "{"
    , "  \"sha\": \"2ba40f9bf9\","
    , "  \"files\": ["
    , "    {\"filename\": \"proposals/2026-07-BitSafe-decentralization-manager-phase-2.md\","
    , "     \"status\": \"renamed\","
    , "     \"previous_filename\": \"proposals/decentralization-manager-phase-2.md\"},"
    , "    {\"filename\": \"proposals/untouched.md\", \"status\": \"modified\"}"
    , "  ]"
    , "}"
    ]
