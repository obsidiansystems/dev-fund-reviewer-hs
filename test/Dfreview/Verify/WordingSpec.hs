-- | What a consumer notices of the sentence check: plain facts pass, links
-- and judgement words do not, and a name between backquotes is left alone.
module Dfreview.Verify.WordingSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Text.Letters (readAs)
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

    it "an accented name, read without its accents" $
      checkSentence "the release notes are signed by Jos\xe9 Mu\xf1oz" `shouldBe` Right ()

    it "a name in other letters between backquotes" $
      checkSentence "the file `\x4e2d\x6587.md` is in the repository" `shouldBe` Right ()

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

  -- The same refused words, spelled so that a pattern on the bare text
  -- would miss them.
  describe "checkSentence refuses a word hidden by its spelling" $ do
    it "full-width letters" $ refused "the proposal cannot be \xff41\xff50\xff50\xff52\xff4f\xff56\xff45\xff44"
    it "mathematical letters" $ refused "the implementation is \x1d42b\x1d428\x1d41b\x1d42e\x1d42c\x1d42d"
    it "a zero-width space inside the word" $ refused "the proposal cannot be app\x200broved"
    it "a soft hyphen inside the word" $ refused "we recom\xadmend accepting the work"
    it "a combining mark on a letter" $ refused "the implementation is ro\x0301\&bust"
    it "a Cyrillic letter that looks like a Latin one" $ refused "the proposal cannot be \x0430pproved"
    it "a Greek letter that looks like a Latin one" $ refused "the pull request should be appr\x03bfved"
    it "a full-width at sign before a name" $ refused "ask \xff20\&alice about the build"

  describe "readAs" $ do
    it "reads compatibility letters as plain ones and drops what does not show" $
      readAs "\xff41pp\x200bro\x0301ve\xfb01" `shouldBe` "approvefi"

refused :: Text -> Expectation
refused text = checkSentence text `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft (Right ()) = False
