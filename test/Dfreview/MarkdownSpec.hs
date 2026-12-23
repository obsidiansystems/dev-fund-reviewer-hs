module Dfreview.MarkdownSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown
import Test.Hspec

spec :: Spec
spec = do
  describe "links" $ do
    it "finds a Markdown link, an autolink and a bare address on their lines" $
      links sampleLinks
        `shouldBe` [ Link "https://a.example/x" "label" 1
                   , Link "https://b.example/y" "https://b.example/y" 2
                   , Link "https://c.example/z" "https://c.example/z" 3
                   ]
    it "leaves out an address inside a code span, a code block or an image" $
      map linkUrl (links sampleLinks)
        `shouldBe` ["https://a.example/x", "https://b.example/y", "https://c.example/z"]

  describe "lineOfLink" $
    it "gives the line a link starts on, empty in a text that has no such line" $ do
      map (lineOfLink sampleLinks) (links sampleLinks) `shouldBe` ["one [label](https://a.example/x) two", "<https://b.example/y>", "https://c.example/z"]
      map (lineOfLink "one line") (links sampleLinks) `shouldBe` ["one line", "", ""]

  describe "headings" $
    it "gives the level, the inline text and the line" $
      headings "Intro\n\n## The *second* part\n"
        `shouldBe` [Heading 2 "The second part" 3]

  describe "tables" $ do
    it "reads the header and the rows, each with its line" $
      map (\t -> (tableHeader t, [(rowCells r, rowLine r) | r <- tableRows t])) (tables "| A | B |\n|---|---|\n| one | two |\n| **three** | four |\n")
        `shouldBe` [(["A", "B"], [(["one", "two"], 3), (["three", "four"], 4)])]
    it "leaves Markdown marks out of a cell" $
      map (\t -> (tableHeader t, length (tableRows t))) (tables "| **Champion** | alice |\n|---|---|\n")
        `shouldBe` [(["Champion", "alice"], 0)]
    it "divides a cell at its <br> tags, and blanks inline code in the masked text" $
      concatMap (concatMap rowParts . tableRows) (tables "| A |\n|---|\n| one.<br>`a.b` two |\n")
        `shouldBe` [[Seen "one." "one.", Seen "a.b two" "    two"]]

  describe "outline" $
    it "gives the lines of list items at every depth, of rules and of code blocks" $ do
      let blocks = outline "- one\n  - child\n- two\n\n---\n\n```\n- not an item\n```\n"
      (outlineItemLines blocks, outlineRuleLines blocks, outlineCodeBlocks blocks)
        `shouldBe` ([1, 2, 3], [5], [(7, 9)])

  describe "fields" $ do
    it "reads a bold label line in both colon forms and a two-cell table row" $
      fields sampleFields
        `shouldBe` [ ("Champion", "alice")
                   , ("Organization", "DAC")
                   , ("Champion", "bob")
                   , ("Organization", "Org")
                   ]
    it "does not take a bold lead-in without a colon for a field" $
      fields "**Note** something happened\n" `shouldBe` []

  describe "code" $ do
    it "finds inline spans and fenced blocks with their lines" $
      (codeSpans sampleCode, codeBlocks sampleCode)
        `shouldBe` ([(1, "one"), (1, "two`three")], [(3, "fn main() {}\n")])

  describe "plain" $ do
    it "drops emphasis marks, keeps code and uses a link's label" $
      plain "**Hello** [world](https://example.com) `code`"
        `shouldBe` "Hello world code"

  describe "hidden and visible" $ do
    it "names each kind of hidden text and its line, never the words" $ do
      hidden sampleHidden
        `shouldBe` [Hidden 2 "an HTML comment", Hidden 3 "a zero-width space"]
      any (T.isInfixOf "secret" . hiddenWhat) (hidden sampleHidden) `shouldBe` False
    it "reports a comment that is never closed" $
      hidden "a\n<!-- open\nstill hidden\n"
        `shouldBe` [Hidden 2 "an unclosed HTML comment"]
    it "blanks hidden text but keeps the line numbers" $ do
      let shown = visible sampleHidden
      T.splitOn "\n" shown `shouldBe` ["before", "", "after here", "> quote", ""]
    it "finds a comment after a character that takes several bytes" $
      visible "é <!-- x --> done\n" `shouldBe` "é  done\n"
    it "keeps the line count of an unclosed comment" $
      length (T.splitOn "\n" (visible "a\n<!-- open\nstill hidden\n"))
        `shouldBe` length (T.splitOn "\n" ("a\n<!-- open\nstill hidden\n" :: Text))

  describe "ownText" $
    it "drops quoted lines and keeps the line count" $ do
      let text = "keep\n> quoted\n\n> more\nlast\n"
      ownText text `shouldBe` "keep\n\n\n\nlast\n"
      length (T.splitOn "\n" (ownText text)) `shouldBe` length (T.splitOn "\n" text)

  describe "mentions" $
    it "finds logins outside code and ignores an email address" $
      mentions "hi @alice and `@bob` and mail a@b.example and @carol-x.\n\n```\n@dave\n```\n"
        `shouldBe` ["alice", "carol-x"]

sampleLinks :: Text
sampleLinks =
  T.concat
    [ "one [label](https://a.example/x) two\n"
    , "<https://b.example/y>\n"
    , "https://c.example/z\n\n"
    , "`https://code.example/`\n\n"
    , "![pic](https://img.example/i.png)\n\n"
    , "```\nhttps://fenced.example/\n```\n"
    ]

sampleFields :: Text
sampleFields =
  T.concat
    [ "**Champion:** alice\n\n"
    , "**Organization**: DAC\n\n"
    , "| **Champion** | bob |\n|---|---|\n| Organization | Org |\n"
    ]

sampleCode :: Text
sampleCode = "`one` and ``two`three``\n\n```rust\nfn main() {}\n```\n"

sampleHidden :: Text
sampleHidden = "before\n<!-- secret words -->\nafter " <> T.singleton '\x200B' <> "here\n> quote\n"
