-- | Tests of attestation discovery and of reading a posted test log.
module Dfreview.Checks.AttestationsSpec (spec) where

import Data.Text (Text)
import Dfreview.Checks.Attestations (Attestation (..), findAttestations)
import Dfreview.Checks.Trace (logCommits, logTests, testIdent)
import Dfreview.Markdown (Link (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "findAttestations" $ do
    it "reads a linked attestation from the account its sentence names" $
      findAttestations
        "Thanks: [attestation from @alice](https://github.com/acme/tool/issues/7#issuecomment-99)."
        [commentLink "https://github.com/acme/tool/issues/7#issuecomment-99"]
        `shouldBe` [Attestation "https://github.com/acme/tool/issues/7#issuecomment-99" "alice" 1]
    it "reads a letter of support under a label" $
      findAttestations
        "Letters of support: [the audit letter](https://github.com/acme/tool/pull/4)"
        [Link "https://github.com/acme/tool/pull/4" "the audit letter @bob" 1]
        `shouldBe` [Attestation "https://github.com/acme/tool/pull/4" "bob" 1]
    it "ignores a sentence with no attestation word" $
      findAttestations
        "We fixed [the bug](https://github.com/acme/tool/issues/7) from @alice."
        [Link "https://github.com/acme/tool/issues/7" "the bug" 1]
        `shouldBe` []
    it "ignores a link that is not a comment or item" $
      findAttestations
        "An attestation from @alice is [here](https://example.com/letter)."
        [commentLink "https://example.com/letter"]
        `shouldBe` []
  describe "logCommits" $ do
    it "reads the commit a rebuild names" $
      logCommits "HEAD is now at 1234abc Build the client"
        `shouldBe` ["1234abc"]
    it "reads a checkout and a commit line" $
      logCommits "git checkout deadbeef\ncommit 0123456789abcdef0123456789abcdef01234567"
        `shouldBe` ["deadbeef", "0123456789abcdef0123456789abcdef01234567"]
    it "reads no commit from a log that names none" $
      logCommits "running 2 tests\ntest result: ok. 2 passed"
        `shouldBe` []
  describe "logTests" $ do
    it "reads cargo's passing tests" $
      logTests cargoLog `shouldBe` ["tests::adds", "tests::subtracts"]
    it "reads Go's passing tests" $
      logTests goLog `shouldBe` ["TestAdd", "TestSub"]
    it "reads pytest's passing tests" $
      logTests pytestLog `shouldBe` ["tests/test_tool.py::test_add", "tests/test_tool.py::test_sub[1]"]
  describe "testIdent" $ do
    it "searches for the test function, not its module path" $
      testIdent "tests::adds" `shouldBe` "adds"
    it "drops pytest's parameters" $
      testIdent "tests/test_tool.py::test_sub[1]" `shouldBe` "test_sub"
    it "keeps a Go test name whole" $
      testIdent "TestAdd" `shouldBe` "TestAdd"

commentLink :: Text -> Link
commentLink url = Link url "attestation from @alice" 1

cargoLog :: Text
cargoLog =
  "running 2 tests\n\
  \test tests::adds ... ok\n\
  \test tests::subtracts ... ok\n\
  \\n\
  \test result: ok. 2 passed; 0 failed\n"

goLog :: Text
goLog =
  "ok  \texample.com/tool\t0.002s\n\
  \--- PASS: TestAdd (0.00s)\n\
  \--- PASS: TestSub (0.00s)\n"

pytestLog :: Text
pytestLog =
  "tests/test_tool.py::test_add PASSED\n\
  \tests/test_tool.py::test_sub[1] PASSED\n"
