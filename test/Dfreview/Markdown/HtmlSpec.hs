-- | Tests of the HTML blocks of a comment, written in Markdown.
module Dfreview.Markdown.HtmlSpec (spec) where

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (Link (..), hidden, hiddenLine, images, inMarkdown, links, ownText, plain, visible)
import Test.Hspec (Spec, describe, it, shouldBe)

-- | An HTML block in Markdown, without the blank lines around it.
written :: Text -> Text
written = T.dropAround (== '\n') . inMarkdown

spec :: Spec
spec = describe "inMarkdown" $ do
  it "gives back a text without an HTML block, also one with tags in a line, in code or in a comment" $
    forM_ ["# One\r\n\r\nTwo <b>words</b> and <img src=\"https://a.example/1.png\">.\r\n", "```\n<p>One</p>\n```\n", "    <p>One</p>\n", "<!-- <p>One</p> -->\n\nTwo\n", ""] $ \text ->
      inMarkdown text `shouldBe` text

  it "writes a block between blank lines, and keeps the Markdown before and after it" $ do
    inMarkdown "One\n<p>Two</p>\n\n*Three*\n\n<p>Four</p>" `shouldBe` "One\n\nTwo\n\n\n*Three*\n\n\nFour\n"
    inMarkdown "One\r<p>Two</p>\r\nmore\r\n\r\nThree" `shouldBe` "One\n\nTwo\n\nmore\n\n\nThree"

  it "leaves out a closing tag that closes none, and takes that of a break for a break and that of a paragraph for the end of one" $ do
    written "<p>One<br>Two</br>Three<br/>Four</p>" `shouldBe` "One\nTwo\nThree\nFour"
    written "<ul><li>One</p></li><li><b><i>Two</b></i></li></ul>" `shouldBe` "- One\n- **Two**"
    written "<div>One</p>Two</div>" `shouldBe` "One\n\nTwo"
    written "<div><table><tr><td>One</div></td><td>Two</td></tr></table></div>" `shouldBe` "| One | Two |\n| --- | --- |"

  it "ends an item, a cell and a row without a closing tag where the next one starts, each in its own list or table" $ do
    written "<ul><li>One<ol><li>Two <b>2</b><ul><li>Three</ul></ol><li>Four</ul>" `shouldBe` "- One\n  1. Two **2**\n     - Three\n- Four"
    written "<table><thead><tr><th>Net<th>Runs<tbody><tr><td>Dev<td>12<tr><td>Test<td>3</table>" `shouldBe` "| Net | Runs |\n| --- | --- |\n| Dev | 12 |\n| Test | 3 |"
    written "<table><thead><th>Net</th><th>Runs</th></thead><tbody><tr><td>Dev</td><td>12</td></tr></tbody></table>" `shouldBe` "| Net | Runs |\n| --- | --- |\n| Dev | 12 |"
    written "<table><td>One<td>Two<tr><td>Three</table>" `shouldBe` "| One | Two |\n| --- | --- |\n| Three |"
    written "<table><tr><td><table><tr><td>One</table><td>Two</table>" `shouldBe` "| \\| One \\| \\| --- \\| | Two |\n| --- | --- |"

  it "writes the words that stand beside the cells of a table before it" $
    written "<table><caption>Runs</caption><tbody><tr><td>One</td>Two</td><td>Three</td></tr></tbody></table>" `shouldBe` "Runs\n\nTwo\n\n| One | Three |\n| --- | --- |"

  it "ends a paragraph at a tag that starts a block, also one that is never closed, and starts a line at a break" $ do
    written "<div><p>One\n  and  more</p><p>Two<br>on the next line</p></div>" `shouldBe` "One and more\n\nTwo\non the next line"
    written "<p>One<p>Two<hr>Three" `shouldBe` "One\n\nTwo\n\n---\n\nThree"
    written "<center>One</center>\n<span>Two</span> three" `shouldBe` "One\n\nTwo three"

  it "writes a heading with its level, on one line, and none for one without words" $ do
    written "<h1>Report</h1>\n<H3>The <em>first</em>\n  part</H3><p>Done.</p>" `shouldBe` "# Report\n\n### The first part\n\nDone."
    written "<div>One<h2><br></h2>Two</div>" `shouldBe` "One\n\nTwo"
    written "<div><a href=\"https://a.example\">\n<h2>Delivery</h2></a></div>" `shouldBe` "## [Delivery](https://a.example)"

  it "keeps the blocks that stand in a bold tag" $
    written "<div align=\"center\"><b><h1>Delivery</h1><p>The server.</p></b></div>" `shouldBe` "# Delivery\n\nThe server."

  it "writes bold text and code with their marks beside the words" $ do
    written "<p><strong>Canton </strong>3.5.7, <b></b><code>make test</code> and <code>a`b</code>.</p>" `shouldBe` "**Canton** 3.5.7, `make test` and `` a`b ``."
    plain (written "<p>Run <code>a``b</code>.</p>") `shouldBe` "Run a``b."

  it "writes struck text with its marks, and sets a raised number apart from the one before it" $
    written "<p><del>The app</del> is moved, <s></s>10<sup>6</sup> transfers by the 1<sup>st</sup> day.</p>" `shouldBe` "~~The app~~ is moved, 10^6 transfers by the 1st day."

  it "writes links and pictures, one inside the other too, whatever stands in the address" $ do
    written "<p>See <a href=\" https://a.example/x?a=1&amp;b=2 \">the\n<b>app</b></a> and <a name=\"y\">this</a>.</p>" `shouldBe` "See [the **app**](https://a.example/x?a=1&b=2) and this."
    written "<img width=\"900\" alt=\"the result\" src=\"https://a.example/1.png\" />" `shouldBe` "![the result](https://a.example/1.png)"
    let nested = inMarkdown "<p><a href=\"https://a.example/a_(b)\"><img src=\"https://a.example/2 3.png\"></a></p>"
    (map linkUrl (links nested), map linkUrl (images nested)) `shouldBe` (["https://a.example/a_%28b%29"], ["https://a.example/2%203.png"])
    -- the work does not double with each link around another
    written ("<p>" <> T.replicate 40 "<a href=\"x\">" <> "One" <> T.replicate 40 "</a>" <> "</p>") `shouldBe` T.replicate 40 "[" <> "One" <> T.replicate 40 "](x)"

  it "reads no attribute as words of the report, such as the alternative text over several lines that a word processor writes" $ do
    let altText = inMarkdown "<p><img alt=\"One&#10;&#10;`two` [3] <b> \\\" src=\"https://a.example/1.png\"></p>"
    images altText `shouldBe` [Link{linkUrl = "https://a.example/1.png", linkLabel = "One `two` [3] <b> \\", linkLine = 2}]
    map linkUrl (links (inMarkdown "<p>It doesn`t <a href=\"x y>) more`\\\">One</a></p>")) `shouldBe` ["x%20y%3E%29%20more%60%5C"]
    written "<p><video src=\"https://a.example/1.mp4 <!--&#10;more\"></video><video src=\"~~~\"></video></p>" `shouldBe` "https://a.example/1.mp4%20%3C!--%0Amore"

  it "reads no sign of a text as one that hides what follows or takes a link apart, since GitHub shows it as it is" $ do
    let comments sign = map hiddenLine (hidden (inMarkdown ("<p>" <> sign <> "</p>\n\n<!-- one -->")))
    map comments ["```", "~~~", "One<br>~~~", "&#13;~~~", "[1]: <!-- two -->"] `shouldBe` [[5], [5], [6], [5], [4, 7]]
    written "<p><del>~2 weeks</del> one</p>" `shouldBe` "\\~~~2 weeks~~ one"
    let signs = inMarkdown "<p>Look!<a href=\"https://a.example/1\">one</a> in C:\\<a href=\"https://a.example/2\">two</a>, it doesn`t <img alt=\"`three`\" src=\"https://a.example/3\"></p>"
    (map linkUrl (links signs), images signs) `shouldBe` (["https://a.example/1", "https://a.example/2"], [Link{linkUrl = "https://a.example/3", linkLabel = "`three`", linkLine = 2}])
    plain (inMarkdown "<p>[1]: done!</p>") `shouldBe` "[1]: done!"
    plain (inMarkdown "<p>Run &lt;<em>image</em>-1&gt; now</p>") `shouldBe` "Run <image-1> now"
    let addresses text = map linkUrl (links (inMarkdown ("<p>" <> text <> "</p>")))
    map addresses ["`https://a.example/4`.", "[five](<a href=\"https://a.example/5\">https://a.example/5</a>)"] `shouldBe` [["https://a.example/4"], ["https://a.example/5"]]

  it "writes a recording as its address on a line of its own" $ do
    written "<p align=\"center\"><video src=\"https://a.example/1.mp4\" controls></video></p>" `shouldBe` "https://a.example/1.mp4"
    written "<div><video controls><source src=\"https://a.example/2.mp4\"></video><iframe src=\"https://a.example/embed/3\"></iframe></div>"
      `shouldBe` "https://a.example/2.mp4\n\nhttps://a.example/embed/3"

  it "writes a list, one inside another too, each item with its mark and its lines indented to it" $ do
    written "<ul>\n<li>One</li>\n<li><p>Two</p>\n<ol><li>a<br>b</li><li>c</li></ol></li>\n</ul>" `shouldBe` "- One\n- Two\n  1. a\n     b\n  2. c"
    written "<ul><li>One</li><ul><li>Two</li></ul></ul>" `shouldBe` "- One\n- - Two"
    written "<ul><li>One<hr>Two<ul><li>Three</li></ul></li></ul>" `shouldBe` "- One\n  \n  ---\n  \n  Two\n  - Three"
    written "<ul><li>One<li>Two</ul>" `shouldBe` "- One\n- Two"
    written "<ol start=\"3\"><li>One</li><li>Two</li></ol>" `shouldBe` "3. One\n4. Two"
    map (\start -> written ("<ol start=\"" <> start <> "\"><li>One</li><li>Two</li></ol>")) ["9223372036854775807", "-1"] `shouldBe` replicate 2 "1. One\n2. Two"

  it "writes a table with a header as long as its longest row, and what stands beside the rows before it" $ do
    written "<table><caption>Runs</caption><thead><tr><th>Net</th></tr></thead><tbody><tr><td>Dev|Net</td><td><p>12</p><p>passed</p></td></tr></tbody></table>"
      `shouldBe` "Runs\n\n| Net |  |\n| --- | --- |\n| Dev\\|Net | 12 passed |"
    written "<table><tr></tr></table>One" `shouldBe` "One"
    written "<table><tr><td>One<td>Two</table>" `shouldBe` "| One | Two |\n| --- | --- |"

  it "keeps a link inside code, without the marks of the code" $
    written "<p>Release <code><a href=\"https://a.example/v1\">v1</a></code></p>" `shouldBe` "Release [v1](https://a.example/v1)"

  it "keeps the lines of a code block, between marks that it does not hold" $ do
    written "<pre><code>make  test\n\n  12 passed</code></pre>" `shouldBe` "```\nmake  test\n\n  12 passed\n```"
    written "<pre>one<br>```</pre>" `shouldBe` "````\none\n```\n````"
    written "<details><summary>Log</summary>\n<pre>\nmake test\n12 passed" `shouldBe` "Log\n\n```\nmake test\n12 passed\n```"

  it "keeps a row and an item together that stand after a blank line in their table or list" $ do
    written "<table>\n\n<tr><td>Demo</td><td>live</td></tr>\n</table>" `shouldBe` "| Demo | live |\n| --- | --- |"
    written "<ul>\n\n<li>One</li>\n<li>Two</li>\n</ul>" `shouldBe` "- One\n\n- Two"

  it "writes a quote as one, which is no word of the comment's author" $ do
    written "<blockquote><p>One</p><p>Two</p></blockquote>" `shouldBe` "> One\n> \n> Two"
    T.strip (ownText (inMarkdown "<blockquote>Their words</blockquote>\n<p>Ours</p>")) `shouldBe` "Ours"

  it "gives the summary of a fold, and leaves the Markdown in it as it is" $
    inMarkdown "<details>\n<summary>The <b>log</b></summary>\n\n```\n<p>\n```\n\n</details>" `shouldBe` "\nThe **log**\n\n\n```\n<p>\n```\n\n"

  it "keeps each comment without its words, below its block, also one inside code or beside the rows of a table, but none of a quote" $ do
    let text = inMarkdown "<p>One <!-- a -- b --> two</p>\n<pre>12 passed <!-- all --></pre>\n<p>Three <!-- and so on"
        table = inMarkdown "<table><tbody><!-- one --><tr><td><!-- two --><a href=\"https://a.example\">App</a></td></tr></tbody></table>"
        line = inMarkdown "<p><!-- one --><a href=\"https://a.example\">App</a></p>"
        quote = inMarkdown "<blockquote>Their words <!-- one --></blockquote>"
    map hiddenLine (hidden text) `shouldBe` [10, 12, 14]
    [(length (hidden one), map linkUrl (links one)) | one <- [table, line, quote]] `shouldBe` [(2, ["https://a.example"]), (1, ["https://a.example"]), (0, [])]
    T.words (visible text) `shouldBe` ["One", "two", "```", "12", "passed", "```", "Three"]

  it "makes no quote of a line that starts with the sign of one" $
    T.strip (ownText (inMarkdown "<p>Uptime:<br>&gt; 99.9 %</p>")) `shouldBe` "Uptime:\n&gt; 99.9 %"

  it "makes no tag, comment or address of a text that shows one" $
    written "<p>&lt;p&gt; and &lt;!-- one --&gt; and &lt;https://a.example&gt;, 3 &lt; 4 &amp; 5</p>" `shouldBe` "&lt;p> and &lt;!-- one --> and &lt;https://a.example&gt;, 3 < 4 & 5"

  it "keeps the marks of a template that nobody filled in, which are no tags, also one alone on a line of Markdown" $ do
    inMarkdown "Audit:\n\n<TBD>\n" `shouldBe` "Audit:\n\n<TBD>\n"
    written "<p>Audit: <TBD></p>\n<ul><li>Demo: <<<link>>></li><li><FILL IN: the date></li></ul>"
      `shouldBe` "Audit: &lt;TBD>\n\n- Demo: <<&lt;link>>>\n- &lt;FILL IN: the date>"

  it "leaves a block in a quote or in a list, and one with tags nested very deep, as it is" $
    forM_ ["> <p>One</p>\n", "- <p>One</p>\n", T.replicate 51 "<div>" <> "One" <> T.replicate 51 "</div>"] $ \text ->
      inMarkdown text `shouldBe` text
