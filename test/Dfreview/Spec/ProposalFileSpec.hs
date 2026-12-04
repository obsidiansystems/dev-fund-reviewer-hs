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
