-- | What a consumer notices of the sentence check: plain facts pass, links
-- and judgement words do not, and a name between backquotes is left alone.
module Dfreview.Verify.WordingSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Verify.Wording (checkSentence)
import Test.Hspec

spec :: Spec
spec = do
  describe "checkSentence allows" $ do
    it "a plain fact with a past-tense decision word" $
      checkSentence "the pull request was merged on 2026-10-01" `shouldBe` Right ()

    it "a name between backquotes" $
      checkSentence "the template is `approve`" `shouldBe` Right ()

    it "a decision word inside backquotes, even in a modal frame" $
      checkSentence "the pipeline `should merge` is what the tool calls" `shouldBe` Right ()

    it "a fact about a release" $
      checkSentence "version 1.2.0 was released on 2026-09-01" `shouldBe` Right ()

  describe "checkSentence refuses" $ do
    it "an empty sentence" $ refused ""
    it "a sentence longer than 200 characters" $ refused (T.replicate 201 "a")
    it "a link" $ refused "the guide is at https://example.org/page"
    it "an @mention" $ refused "ask @alice about the build"
    it "a Markdown link" $ refused "see [the guide](https://example.org)"
    it "HTML" $ refused "the page has <b>bold</b> words"
    it "a quality word" $ refused "the implementation is robust"
    it "a decision after a modal" $ refused "the pull request should be merged"
    it "a decision after cannot" $ refused "the proposal cannot be approved"
    it "a recommendation" $ refused "we recommend accepting the work"

refused :: Text -> Expectation
refused text = checkSentence text `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft (Right ()) = False
