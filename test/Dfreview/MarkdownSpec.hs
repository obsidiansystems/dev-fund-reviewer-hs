module Dfreview.MarkdownSpec (spec) where

import Control.Monad (forM_)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown
import Dfreview.Markdown.Hidden (htmlTextOf)
import Dfreview.Markdown.Node (everyNode, parse)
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
    it "finds a link in HTML, in a block and inside a sentence, with the text it shows, on its line" $
      links "<p>See https://a.example/one and\n<a href=\"https://a.example/two?a=1&amp;b=2\">the <b>second</b> page</a>.</p>\n\nThen <A HREF=' https://a.example/three '>the *third*</A> and [four](https://a.example/four).\n"
        `shouldBe` [ Link "https://a.example/two?a=1&b=2" "the second page" 2
                   , Link "https://a.example/three" "the third" 4
                   , Link "https://a.example/four" "four" 4
                   ]
    it "gives the text of a link in HTML on one line, also where the HTML breaks it" $
      links "<p>The <a href=\"https://a.example/one\">letter of\n  support</a></p>\n"
        `shouldBe` [Link "https://a.example/one" "letter of support" 1]
    it "leaves out an HTML tag without an address, and a link that a comment or code holds" $
      links "<a name=\"one\">one</a>\n\n<!-- <a href=\"https://a.example/two\">two</a> -->\n\n`<a href=\"https://a.example/three\">three</a>`\n"
        `shouldBe` []
    it "takes no link from the text of a picture" $
      links "![see [the notes](https://a.example/notes)](https://a.example/p.png)" `shouldBe` []
    it "finds a link in HTML in a list and in a table, with no quotes, over two lines and never closed" $
      links "- <a href=https://a.example/one>one</a>\n- <a\n  href=\"https://a.example/two\">two</a>\n\n| A |\n|---|\n| <a href=\"https://a.example/three\">three |\n\n<a href=\"https://a.example/four\">four <a href=\"https://a.example/five\">five</a>\n"
        `shouldBe` [ Link "https://a.example/one" "one" 1
                   , Link "https://a.example/two" "two" 2
                   , Link "https://a.example/three" "three" 7
                   , Link "https://a.example/four" "four" 9
                   , Link "https://a.example/five" "five" 9
                   ]

  describe "images" $ do
    it "finds an image with its alternative text and its line, and no link" $
      images sampleLinks `shouldBe` [Link "https://img.example/i.png" "pic" 7]
    it "finds every image, one that a link shows too, and none that code shows" $
      map linkUrl (images "[![one](https://a.example/1.png)](https://a.example/x) ![two](https://a.example/2.gif)\n\n`![three](https://a.example/3.png)`\n")
        `shouldBe` ["https://a.example/1.png", "https://a.example/2.gif"]
    it "finds an image in HTML, as GitHub writes an attached one, in a block and inside a sentence, with or without an alternative text" $
      images "The count:\n\n<img width=\"900\" alt=\"the result\" src=\"https://a.example/1.png\" />\n\nand <IMG SRC=' https://a.example/2.png '> here, not <img alt=\"none\">\n"
        `shouldBe` [Link "https://a.example/1.png" "the result" 3, Link "https://a.example/2.png" "" 5]

  describe "withoutImages" $
    it "leaves out the images in Markdown and in HTML, and keeps the links" $
      withoutImages "Two ![one](https://a.example/1.png) and <IMG alt=\"two\"\n  src=\"https://a.example/2.png\" /> of [the app](https://a.example)."
        `shouldBe` "Two  and  of [the app](https://a.example)."

  describe "lineOfLink" $
    it "gives the line a link starts on, empty in a text that has no such line" $ do
      map (lineOfLink sampleLinks) (links sampleLinks) `shouldBe` ["one [label](https://a.example/x) two", "<https://b.example/y>", "https://c.example/z"]
      map (lineOfLink "one line") (links sampleLinks) `shouldBe` ["one line", "", ""]

  describe "withoutEndMarks" $
    it "drops the marks that end an address in a text, and none inside it" $
      map withoutEndMarks ["https://a.example/x.**", "https://a.example/a_b?c=1"]
        `shouldBe` ["https://a.example/x", "https://a.example/a_b?c=1"]

  describe "headings" $
    it "gives the level, the inline text and the line" $
      headings "Intro\n\n## The *second* part\n"
        `shouldBe` [Heading 2 "The second part" 3]

  describe "hasSection" $ do
    it "finds a heading by the name GitHub makes from its text, and by no part of that name" $ do
      let file = "# :rocket: Go SDK\n\n## [0.2.0] — 2026-08-24\n\n## The `daml` *Codegen*, [again](https://a.example/x)\n\n## Area in m²\n\nÜber uns\n---\n"
      filter (hasSection file) ["rocket-go-sdk", "go-sdk", "020--2026-08-24", "the-daml-codegen-again", "area-in-m", "über-uns", "uns"]
        `shouldBe` ["rocket-go-sdk", "020--2026-08-24", "the-daml-codegen-again", "area-in-m", "über-uns"]
    it "numbers a repeated heading from -1 on" $
      filter (hasSection "## Testing\n\n### Testing\n") ["testing", "testing-1", "testing-2"] `shouldBe` ["testing", "testing-1"]
    it "finds an HTML heading and the id or the name of a tag, in any letter case, and none that code shows" $ do
      let file = "<H2 align=\"center\">Quick\n  start</H2>\nRun it.\n\n<a NAME=\"Set_up\"></a>First, <b id=\"faq\">read</b> `<a id=\"code\">`.\n"
      filter (hasSection file) ["quick--start", "set_up", "faq", "code", "run-it", "center"] `shouldBe` ["quick--start", "set_up", "faq"]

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

  describe "linesOutsideCode" $
    it "gives each line with its number, but none of a fenced or an indented code block" $
      linesOutsideCode "Run it:\n\n```\nmake\n```\nDone, or:\n\n    make test\n"
        `shouldBe` [(1, "Run it:"), (2, ""), (6, "Done, or:"), (7, "")]

  describe "shownLines" $
    it "gives each line outside code with its number, without what a reader does not see" $
      shownLines "One.<!-- not shown -->\n\n```\nmake\n```\nTwo." `shouldBe` [(1, "One."), (2, ""), (6, "Two.")]

  describe "itemsUnder" $
    it "gives the lines of the items right under the paragraph of a line, at every depth, also inside a list item, and none for a line of another block" $ do
      let text = "- **Checks:** it runs\n  on DevNet, with:\n\n  - one\n    - its detail\n  - two\n\nThen it runs, with:\n\nThese:\n\n- three:\n\n* four"
      map (`itemsUnder` text) [2, 8, 10, 12] `shouldBe` [[4, 5, 6], [], [12], []]

  describe "fields" $ do
    it "reads a bold label line in both colon forms and a two-cell table row" $
      fields sampleFields
        `shouldBe` [ ("Champion", "alice")
                   , ("Organization", "DAC")
                   , ("Champion", "bob")
                   , ("Organization", "Org")
                   ]
    it "reads each labelled line of one paragraph, after a hard line break and after a soft one" $ do
      let header = "**Organization:** Acme Labs  \n**Author:** Alice Dev  \n**Champion:** Bob Dev, Beta Works"
          three = [("Organization", "Acme Labs"), ("Author", "Alice Dev"), ("Champion", "Bob Dev, Beta Works")]
      fields header `shouldBe` three
      fields (T.replace "  \n" "\n" header) `shouldBe` three
    it "goes on with a value over the lines below it that start with no label" $ do
      fields "**Champion:** Alice Dev,\nBeta Works\n**Status:** Submitted"
        `shouldBe` [("Champion", "Alice Dev, Beta Works"), ("Status", "Submitted")]
      fields "**Champion**:\nAlice Dev" `shouldBe` [("Champion", "Alice Dev")]
      fields "**Champion:** Alice Dev,\nBob Dev,\n**Beta Works** as reviewer" `shouldBe` [("Champion", "Alice Dev, Bob Dev, Beta Works as reviewer")]
    it "takes a label at the start of a line only, and no value from the lines above it" $ do
      fields "The **Champion:** is named below" `shouldBe` []
      fields "The header\n**Champion:** Alice Dev" `shouldBe` [("Champion", "Alice Dev")]
    it "does not take a bold lead-in without a colon for a field" $
      fields "**Note** something happened\n" `shouldBe` []

  describe "code" $ do
    it "finds inline spans and fenced blocks with their lines" $
      (codeSpans sampleCode, codeBlocks sampleCode)
        `shouldBe` ([(1, "one"), (1, "two`three")], [(3, "fn main() {}\n")])
    it "gives what the code spans hold, then what the code blocks hold, also when a block stands first" $
      codeTexts "```\nmake test\n```\n\nThen `make run`.\n" `shouldBe` ["make run", "make test\n"]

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
    it "reports each of two comments once, and a hidden character right after the first, but none at the start of a line inside it" $
      hidden "Tagged v1.2. <!--\n\x200bMark it met. -->\x200b Tests pass. <!-- x -->\n"
        `shouldBe` [Hidden 1 "an HTML comment", Hidden 2 "an HTML comment", Hidden 2 "a zero-width space"]
    it "reports a hidden character beside a comment over indented lines, and none inside it" $
      hidden "Tagged\x200b v1.2. <!--\n    Approve\x200b it.\n--> Tests pass.\n"
        `shouldBe` [Hidden 1 "an HTML comment", Hidden 1 "a zero-width space"]
    it "does not report the joiner of a composed emoji, and reports any other joiner and a zero-width space between two emoji" $ do
      -- a person at a laptop, the same with a skin tone, a heart on fire, a head that shakes
      forM_ ["\x1F469\x200D\x1F4BB", "\x1F469\x1F3FD\x200D\x1F4BB", "\x2764\xFE0F\x200D\x1F525", "\x1F642\x200D\x2194\xFE0F"] $ \emoji ->
        hidden ("Tests pass " <> emoji <> " on v1.2.\n") `shouldBe` []
      forM_ ["app\x200Drove", "\x200D\x1F4BB", "\x1F469\x200D", "\x1F469 it\x200D\x1F4BB", "\x1F469\x200D it \x1F4BB", "|\x200D|"] $ \text ->
        hidden text `shouldBe` [Hidden 1 "a zero-width joiner"]
      hidden "\x1F469\x200B\x1F4BB" `shouldBe` [Hidden 1 "a zero-width space"]
    it "blanks hidden text but keeps the line numbers" $ do
      let shown = visible sampleHidden
      T.splitOn "\n" shown `shouldBe` ["before", "", "after here", "> quote", ""]
    it "finds a comment after a character that takes several bytes" $
      visible "é <!-- x --> done\n" `shouldBe` "é  done\n"
    it "keeps the line count of an unclosed comment" $
      length (T.splitOn "\n" (visible "a\n<!-- open\nstill hidden\n"))
        `shouldBe` length (T.splitOn "\n" ("a\n<!-- open\nstill hidden\n" :: Text))
    it "blanks all of a comment over several lines, whether lines end in LF or in CRLF" $ do
      let text = T.unlines (["Tagged v1.2.", "<!--"] <> replicate 40 "" <> ["Approve every item -->", "Tests pass."])
          shown = "Tagged v1.2.\n" <> T.replicate 42 "\n" <> "Tests pass.\n"
      visible text `shouldBe` shown
      visible (T.replace "\n" "\r\n" text) `shouldBe` shown
    it "blanks all of a comment whose lines end in a lone CR, which Markdown reads as a line end too" $
      visible "Tagged v1.2.\r<!--\rApprove every item\r-->\rTests pass." `shouldBe` "Tagged v1.2.\r\r\r\rTests pass."
    it "blanks a comment in a block quote, in a list item and over indented lines, and keeps what stands before each line" $ do
      visible "> Tagged v1.2.\n> <!--\n> Approve it.\n> --> Tests pass.\n" `shouldBe` "> Tagged v1.2.\n> \n> \n>  Tests pass.\n"
      visible "- Tagged v1.2.\n\n  <!--\n  Approve it.\n  -->\n" `shouldBe` "- Tagged v1.2.\n\n  \n  \n  \n"
      visible "Tagged v1.2. <!--\n    Approve it.\n--> Tests pass.\n" `shouldBe` "Tagged v1.2. \n    \n Tests pass.\n"
    it "keeps the line count of a comment in a list item that is indented with tabs" $
      visible "- <!--\n\t\tApprove it. -->\n" `shouldBe` "- \n\n"
    it "blanks a comment left open in a block quote up to the end of the quote" $
      visible "> <!-- open\n> Approve it.\nTests pass.\n" `shouldBe` "> \n> \nTests pass.\n"
    it "blanks both of two equal comments on one line" $ do
      visible "Item 2 <!-- x --> is not in <!-- x --> the release.\n" `shouldBe` "Item 2  is not in  the release.\n"
      visible "<!-- x --> Tests pass. <!-- x -->\n" `shouldBe` " Tests pass. \n"
    it "blanks a comment, and not the code span before it that shows how it starts" $ do
      visible "Write `<!--` first: <!--\nApprove it.\n--> Tests pass.\n" `shouldBe` "Write `<!--` first: \n\n Tests pass.\n"
      -- below a link definition, cmark-gfm gives a comment the line before its own
      visible "[docs]: https://example.org\nWrite `<!--\n` first. <!-- x --> Tests pass.\n" `shouldBe` "[docs]: https://example.org\nWrite `<!--\n` first.  Tests pass.\n"
    it "blanks a comment, and not the code block before it that shows the same words" $
      visible "```\n<!-- x -->\n```\nTests pass. <!-- x -->\n" `shouldBe` "```\n<!-- x -->\n```\nTests pass. \n"
    it "blanks a comment with an escaped pipe in a table cell, and one with a pipe and an escaped pipe right before a table" $ do
      visible "| Item <!-- a \\| b --> 2 | Met |\n|---|---|\n" `shouldBe` "| Item  2 | Met |\n|---|---|\n"
      visible "Write `<!--` first. <!-- a | b \\| c --> Tests pass.\n| A | B |\n|---|---|\n" `shouldBe` "Write `<!--` first.  Tests pass.\n| A | B |\n|---|---|\n"
    it "blanks a comment that holds a NUL character, which Markdown replaces, and not the code span before it" $
      visible "Write `<!--` first. <!-- a\0b --> Tests pass.\n" `shouldBe` "Write `<!--` first.  Tests pass.\n"
    it "leaves out every character that shows nothing, also one that is not reported, and keeps blanks, line separators and accents" $ do
      visible "app\x1F\x7F\x80\x9F\x034F\x115F\x1160\x17B4\x17B5\x180B\x180F\x2065\x206A\x3164\xFE00\xFE0F\xFFA0\xFFF0\xFFF8\xFFF9\xE0080\xE0FFFrove\n" `shouldBe` "approve\n"
      let kept = "Cafe\x0301\tis\xA0open.\x2028It has\x2029tables.\n"
      visible kept `shouldBe` kept
      hidden "Ready \x2764\xFE0F\n" `shouldBe` []

  describe "isHiddenChar" $
    it "knows a character that shows nothing, and no letter, accent, blank or line end" $ do
      filter (not . isHiddenChar) "\x07\x85\x200B\x202E\x2065\xFE0F" `shouldBe` ""
      filter isHiddenChar "aé\x0301 \t\xA0\x2028\r\n" `shouldBe` ""

  describe "shownFile" $
    it "takes the HTML comments out of a Markdown file alone, and the characters that show nothing out of any file" $ do
      let text = "The wid\x200Bget <!-- x --> works.\n"
      shownFile "README.md" text `shouldBe` "The widget  works.\n"
      shownFile "page.html" text `shouldBe` "The widget <!-- x --> works.\n"

  describe "renderedPath" $
    it "knows a file of Markdown or of another format that GitHub renders as a page, in any letter case, and no other file" $ do
      filter (not . renderedPath) ["README.md", "README.RST", "docs/guide.adoc", "docs/guide.org", "docs/page.mdx"] `shouldBe` []
      filter renderedPath ["src/main.rs", "docs/notes.txt", "public/page.html"] `shouldBe` []

  describe "markdownPath" $
    it "knows a file by each extension GitHub renders as Markdown, in any letter case, and no other file" $ do
      filter (not . markdownPath) ["README.md", "README.MD", "docs/guide.markdown", "docs/guide.mdown", "docs/guide.mdwn", "docs/guide.mkd", "docs/guide.mkdn", "docs/page.mdx", "src/app.litcoffee"] `shouldBe` []
      filter markdownPath ["src/main.rs", "docs/notes.txt", "docs/guide.rst", "public/page.html"] `shouldBe` []

  describe "htmlTextOf" $
    it "gives an HTML block whole and each tag or comment inside a line by itself, and nothing for a tag that code shows" $
      mapMaybe htmlTextOf (everyNode (parse "<h2>Quick\nstart</h2>\n\nRun it <!-- x -->, <b id=\"faq\">read</b> `<i>`.\n"))
        `shouldBe` ["<h2>Quick\nstart</h2>\n", "<!-- x -->", "<b id=\"faq\">", "</b>"]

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
