-- | How text a submission or the model wrote is shown in a comment: the
-- same words, with nothing in them that GitHub links or reads as a
-- mention, and a name or a command the model put in backquotes as code.
module Dfreview.Post.EscapeSpec (spec) where

import Data.Set qualified as Set
import Dfreview.Post.Escape (plain, prose)
import Dfreview.Post.Policy (linkProblems)
import Dfreview.Write.Check (liveMentions)
import Test.Hspec

spec :: Spec
spec = do
  describe "plain" $ do
    it "breaks a www address with a zero-width space, so that GitHub does not link it" $ do
      let shown = plain 120 "Publish the guide on www.example.org"
      linkProblems Set.empty shown `shouldBe` []
      shown `shouldBe` "Publish the guide on www\x200b.example.org"
    it "breaks an email address with a zero-width joiner, so that GitHub neither links it nor reads a mention" $ do
      let shown = plain 400 "Contact dev@example.org for access"
      linkProblems Set.empty shown `shouldBe` []
      liveMentions shown `shouldBe` []
      shown `shouldBe` "Contact dev@\x200d\&example.org for access"
    it "breaks a GH- reference and the path of an issue, a pull request or a discussion, in any letter case, so that GitHub links none" $ do
      plain 200 "Fixed in GH-7 and github.com/acme/sdk/pull/19, see acme/sdk/issues/3"
        `shouldBe` "Fixed in GH-\x200b\&7 and github.com/acme/sdk/pull\x200b/19, see acme/sdk/issues\x200b/3"
      plain 200 "gh-7, acme/sdk/Issues/3 and acme/sdk/discussions/4"
        `shouldBe` "gh-\x200b\&7, acme/sdk/Issues\x200b/3 and acme/sdk/discussions\x200b/4"
    it "drops the characters a reader does not see, such as a right-to-left override" $
      plain 200 "The tests pass\x202E on Linux\x200B."
        `shouldBe` "The tests pass on Linux."

  describe "prose" $ do
    it "shows what stands in backquotes as code on one line, such as a command or a pattern" $
      map (prose 200) ["The review's `dpm build\n&& dpm test` left out the tests of `canton-*`.", "It ran `npx @acme/sdk https://acme.example <dir>`."]
        `shouldBe` ["The review's `dpm build && dpm test` left out the tests of `canton-*`.", "It ran `npx @acme/sdk https://acme.example <dir>`."]
    it "keeps the backquotes that enclose no single span as characters, also where the cut took the closing one" $
      map (prose 20) ["It reads `flag.", "The ``run`` step.", "It reads `a``b`.", "It starts `scripts/run.sh`."]
        `shouldBe` ["It reads \\`flag.", "The \\`\\`run\\`\\` step.", "It reads \\`a\\`\\`b\\`.", "It starts \\`scripts/…"]
    it "adds nothing after a backquoted span that ends the sentence" $
      prose 200 "The parse_config function is defined in `src/Config.hs`"
        `shouldBe` "The parse\\_config function is defined in `src/Config.hs`"
    it "drops the characters a reader does not see from a sentence with a backquoted name" $
      prose 200 "The `run` script\x202E exits 0."
        `shouldBe` "The `run` script exits 0."
