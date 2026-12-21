module Dfreview.Spec.ProposalFileSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Spec.Proposal.File
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Proposal.File" $ do
  text <- runIO sampleText
  it "reads the Champion and Organization fields of this grant's proposal" $ do
    fieldValue "Champion" text `shouldBe` Just "Shaul Kfir, Digital Asset"
    fieldValue "Organization" text `shouldBe` Just "Obsidian Systems and FTP"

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
      `shouldBe` Just "Akshay Sinha, Alpend (@akshaysinha100), Tobias von Vignau, Digital Asset (@VinyoDA)"

  it "reads the plural Champions field of the pull request template, and gives one line when two fields agree" $ do
    championLines "**Champions:** Akshay Sinha ([@akshaysinha100](https://github.com/akshaysinha100)), Tobias von Vignau ([@VinyoDA](https://github.com/VinyoDA))\n\n"
      `shouldBe` Just "Akshay Sinha (@akshaysinha100), Tobias von Vignau (@VinyoDA)"
    championLines "**Champion:** Shaul Kfir, Digital Asset\n\n**Champions:** Shaul Kfir, Digital Asset\n"
      `shouldBe` Just "Shaul Kfir, Digital Asset"

  it "names no champion for a proposal that names none" $ do
    championLines "**Champion:**\n\n**Organization:** Obsidian Systems and FTP\n" `shouldBe` Nothing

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
