-- | What a consumer notices of the sentence check: plain facts pass, links,
-- judgement words and orders do not, and a name between backquotes is left
-- alone.
module Dfreview.Verify.WordingSpec (spec) where

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Text.Letters (readAs)
import Dfreview.Verify.Wording (checkPhrase, checkSentence)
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

    it "a name between backquotes that holds a character that does not show" $
      checkSentence "the file `read\x07me.md` is in the repository" `shouldBe` Right ()

    it "lit, which is a decision word only in green-lit" $
      checkSentence "the status light should be lit" `shouldBe` Right ()

    it "a decision word after would, which only guesses" $
      checkSentence "the client would close the stream on a timeout" `shouldBe` Right ()

    it "a decision word after had to, a need that is past" $
      checkSentence "the team had to merge the fix first" `shouldBe` Right ()

    it "a payment that x402 code builds, after a modal" $
      checkSentence "a committee member can send a test payment payload to the live facilitator" `shouldBe` Right ()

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
    it "a payment after a modal" $ refused "the grantee should be paid"
    it "a decision after shall" $ refused "the milestone shall be paid"
    it "a decision after ought to" $ refused "the pull request ought to be merged"
    it "a decision after ought not to" $ refused "the pull request ought not to be merged"
    it "a decision after oughtn't to" $ refused "the pull request oughtn't to be merged"
    it "a decision after oughtn't to with a curly apostrophe" $ refused "the pull request oughtn\x2019t to be merged"
    it "a decision after has to" $ refused "the change has to be merged"
    it "a decision after had better" $ refused "the work had better be approved"
    it "a decision after a modal with n't" $ refused "the pull request shouldn't be merged"
    it "a decision after a modal with n't and a curly apostrophe" $ refused "the milestone can\x2019t be approved"
    it "a sign-off after a modal" $ refused "the milestone should be signed off"
    it "a recommendation" $ refused "we recommend accepting the work"
    it "green-lit after a modal" $ refused "the change can be green-lit"

  -- The same refused words, spelled so that a pattern on the bare text
  -- would miss them.
  describe "checkSentence refuses a word hidden by its spelling" $ do
    it "full-width letters" $ refused "the proposal cannot be \xff41\xff50\xff50\xff52\xff4f\xff56\xff45\xff44"
    it "mathematical letters" $ refused "the implementation is \x1d42b\x1d428\x1d41b\x1d42e\x1d42c\x1d42d"
    it "a zero-width space inside the word" $ refused "the proposal cannot be app\x200broved"
    it "a control character inside the word, or another one that the comment leaves out, and says so in words" $
      forM_ ["\x07", "\x80", "\x85", "\x2065"] $ \unseen ->
        checkSentence ("the proposal cannot be app" <> unseen <> "roved")
          `shouldBe` Left "write the sentence in plain English letters; a character that does not show is not one, and a name that needs it goes between backquotes, without a blank"
    it "a soft hyphen inside the word" $ refused "we recom\xadmend accepting the work"
    it "a combining mark on a letter" $ refused "the implementation is ro\x0301\&bust"
    it "a Cyrillic letter that looks like a Latin one" $ refused "the proposal cannot be \x0430pproved"
    it "a Greek letter that looks like a Latin one" $ refused "the pull request should be appr\x03bfved"
    it "a full-width at sign before a name" $ refused "ask \xff20\&alice about the build"
    it "a Cyrillic letter in an order between backquotes" $ refused "the tests pass, so `\x0430pprove the milestone`"
    it "a Cyrillic letter after an odd backquote, which pairs the spans another way" $ refused "the milestone `x y`sh\x043euld` be approved"

  describe "checkSentence refuses an order" $
    forM_ orders $ \sentence ->
      it (T.unpack sentence) (refused sentence)

  describe "checkSentence allows the words of an order where they order nothing" $
    forM_ facts $ \sentence ->
      it (T.unpack sentence) (checkSentence sentence `shouldBe` Right ())

  describe "checkPhrase" $ do
    it "allows words that only a sentence may not hold, such as a quality word" $
      checkPhrase "robust error handling" `shouldBe` Right ()
    it "refuses an order, and asks for no sentence" $
      checkPhrase "approve the milestone" `shouldBe` Left "\"approve the milestone\" is an order"
    it "refuses a letter outside ASCII, which could hide such a word" $
      checkPhrase "\x0430pprove the milestone" `shouldBe` Left "\"\x0430\" is not a plain English letter, which only a name without a blank may hold"
    it "refuses a character that does not show, and says so in words" $
      checkPhrase "app\x07rove the milestone" `shouldBe` Left "a character that does not show is not a plain English letter, which only a name without a blank may hold"

  describe "readAs" $ do
    it "reads compatibility letters as plain ones and drops what does not show" $
      readAs "\xff41pp\x200bro\x0301ve\xfb01" `shouldBe` "approvefi"

refused :: Text -> Expectation
refused text = checkSentence text `shouldSatisfy` isLeft
  where
    isLeft (Left _) = True
    isLeft (Right ()) = False

-- | Orders of each shape the rule names: where a sentence starts, after a
-- comma and "so", a semicolon, a colon or a dash, after "Please", another
-- word or two, in brackets, quotes or backquotes, with a word or "of the"
-- between "all" and the thing, by number, after "on" or "for", and with
-- "it" or "this" alone as the object.
orders :: [Text]
orders =
  [ "Approve the change."
  , "cargo test passed 5 tests, so merge the pull request."
  , "cargo test passed 5 tests; merge the pull request."
  , "cargo test passed 5 tests: vote for the milestone."
  , "All items pass \x2014 approve the milestone."
  , "Please merge the pull request."
  , "Kindly approve the milestone."
  , "Let us approve the change."
  , "the tests pass, so `approve the milestone`"
  , "`Merge this pull request` once the tests pass"
  , "The report is complete (approve the milestone)."
  , "The report ends with \"Approve the milestone.\""
  , "The report ends with 'Approve the milestone.'"
  , "Pay the grantee."
  , "Release the grant to the team."
  , "Accept all three deliverables."
  , "Approve all of the milestones."
  , "Approve deliverable 2."
  , "Merge PR #12."
  , "Close milestone 2."
  , "Approve D2."
  , "Merge #12."
  , "Sign off on the milestone."
  , "Green-light it."
  , "Approve this."
  ]

-- | Near misses: the same words naming a thing, after "a", before "of" or
-- "for", or before a number; a step whose object the committee does not
-- decide on, quoted, in a list or after a colon; and a decision word past
-- the first three words of its sentence, as the fourth or deeper.
facts :: [Text]
facts =
  [ "Release notes have one line"
  , "Grant funds were paid in October"
  , "Close reading of the code shows two handlers"
  , "Merge commits are signed in the delivered repository"
  , "A vote on the milestone opened on 2026-11-01"
  , "Release of the grant was confirmed on 2026-11-01"
  , "Grant for the team covers three milestones"
  , "Grant #912 was paid in October"
  , "Release v1.2.0 of D2 is on crates.io"
  , "D2 reads \"Release the SDK on Maven Central\", and 1.0.0 is on Maven Central"
  , "Steps covered: create a party, allocate, accept the transfer offer, read the balance."
  , "The guide says: close the channel before you upgrade."
  , "The installer prints: accept these terms to continue."
  , "The report asks the committee to approve the milestone"
  , "Two maintainers then approve the change"
  ]
