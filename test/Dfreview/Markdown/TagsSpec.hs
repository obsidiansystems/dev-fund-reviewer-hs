-- | Tests of the pairs that the tags of some HTML make.
module Dfreview.Markdown.TagsSpec (spec) where

import Data.Text (Text)
import Dfreview.Markdown.Tags (attributeOf, paired)
import Test.Hspec (Spec, describe, it, shouldBe)
import Text.HTML.TagSoup (parseTags, renderTags)

-- | Some HTML with its tags in pairs.
inPairs :: Text -> Text
inPairs = renderTags . paired . parseTags

spec :: Spec
spec = do
  describe "paired" $ do
    it "closes an item, a cell and a row where the next one starts or their list or table ends, but none around that list or table" $ do
      inPairs "<ul><li>One<ol><li>Two</ol><li>Three</ul>" `shouldBe` "<ul><li>One<ol><li>Two</li></ol></li><li>Three</li></ul>"
      inPairs "<table><tr><th>One<th>Two<tr><td>Three</table>" `shouldBe` "<table><tr><th>One</th><th>Two</th></tr><tr><td>Three</td></tr></table>"

    it "leaves out a closing tag that closes none or one outside its table, but takes that of a break for a break and that of a paragraph for an empty one" $ do
      inPairs "<p>One</i></br>Two</p></p>" `shouldBe` "<p>One<br>Two</p><p></p>"
      inPairs "<div><table><tr><td>One</div></td></tr></table></div>" `shouldBe` "<div><table><tr><td>One</td></tr></table></div>"

  describe "attributeOf" $
    it "gives the value without the blanks around it, and none for a tag without the attribute" $
      map (attributeOf "src") [[("alt", "a"), ("src", " https://a.example/1.png\n")], [("alt", "a")]] `shouldBe` [Just "https://a.example/1.png", Nothing]
