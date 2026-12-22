-- | Tests of finding the delivered tests that skip or stop early without a
-- name.
module Dfreview.Checks.TestReadsSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.TestReads (envNames, skippingTests, testsVerdict)
import Dfreview.Config.Rules (Rule (..))
import Dfreview.Types.Check (Check (..), Severity (..))
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "envNames" $
    it "gives the name of each form in which Rust, Node, Bun, Vite, Python and Go read a variable, and none for a name put together at run time" $
      envNames "env::var(\"V_1\") env::var_os(\"V_2\") process.env.V_3 process.env?.V_4 process.env['V_5'] process.env?.[\"V_6\"] Bun.env.V_7 Bun.env[\"V_8\"] import.meta.env.V_9 os.environ[\"V_10\"] os.environ.get('V_11') os.getenv(\"V_12\") os.Getenv(\"V_13\") os.LookupEnv(\"V_14\") process.env[prefix + \"V_15\"]"
        `shouldBe` ["V_" <> T.pack (show n) | n <- [1 .. 14 :: Int]]
  describe "skippingTests" skippingSpec
  describe "testsVerdict" $ do
    it "leads with the name the tests need, gives their file at the delivered commit and keeps the rule's severity" $ do
      let found = testsVerdict rules sdk [("CANTON_TEST_JSON_ENDPOINT", "crates/canton-ledger/tests/live.rs", test) | test <- ["json_transport_version_and_ledger_end", "json_bad_token_is_an_http_error"]]
      map checkDetail found
        `shouldBe` ["CANTON_TEST_JSON_ENDPOINT is needed by 2 tests of crates/canton-ledger/tests/live.rs (json_transport_version_and_ledger_end, json_bad_token_is_an_http_error), and neither the README nor the delivery report names it. Without it they skip or stop early, so a reader who follows those docs does not run them."]
      map checkUrl found `shouldBe` [Just "https://github.com/acme/sdk/blob/0123456789abcdef/crates/canton-ledger/tests/live.rs"]
      map checkSeverity found `shouldBe` [Major]
    it "counts the tests by file where naming them would not fit in a finding's line, and in all at a guessed commit, whose check a fold shows" $ do
      let skips = [(name, "crates/ledger/tests/" <> T.unpack file <> ".rs", "a_test_that_needs_a_running_participant_node_" <> file) | name <- ["LEDGER_URL", "LEDGER_TOKEN"], file <- ["submit", "stream", "query", "admin"]]
      map checkDetail (testsVerdict Map.empty sdk skips <> testsVerdict Map.empty sdk{targetGuessed = True} skips)
        `shouldBe` [ "LEDGER_URL is needed by 1 test of crates/ledger/tests/submit.rs and 1 test of crates/ledger/tests/stream.rs and 1 test of crates/ledger/tests/query.rs and 1 test of crates/ledger/tests/admin.rs; LEDGER_TOKEN is needed by 1 test of crates/ledger/tests/submit.rs and 1 test of crates/ledger/tests/stream.rs and 1 test of crates/ledger/tests/query.rs and 1 test of crates/ledger/tests/admin.rs, and neither the README nor the delivery report names them. Without them they skip or stop early, so a reader who follows those docs does not run them."
                   , "LEDGER_URL and LEDGER_TOKEN are needed by 4 tests in 4 files, and neither the README nor the delivery report names them. Without them they skip or stop early, so a reader who follows those docs does not run them."
                   ]
  where
    rules = Map.singleton "MS-NAMES" (Rule{ruleId = "MS-NAMES", ruleSeverity = Major, ruleTitle = "Settings"})
    sdk = Target{targetRepo = "acme/sdk", targetSha = "0123456789abcdef", targetHow = "release v1.0.0 named in the delivery report", targetGuessed = False, targetBeforeReport = True}

skippingSpec :: Spec
skippingSpec = do
  it "finds a Rust test that returns early without a name, and not one that reads a name it can do without" $
    skippingTests "crates/canton-ledger/tests/live.rs" liveSuite
      `shouldBe` [("CANTON_TEST_JSON_ENDPOINT", "json_transport_version_and_ledger_end")]
  it "reads a Go test that skips, a Python test marked to skip and a TypeScript test that returns early" $
    map (uncurry skippingTests) [("ledger_test.go", goSuite), ("tests/test_ledger.py", pythonSuite), ("test/ledger.test.ts", scriptSuite)]
      `shouldBe` [[("LEDGER_URL", "TestLedger")], [("LEDGER_URL", "test_ledger")], [("LEDGER_URL", "reads the ledger")]]
  it "leaves out a name a CI service sets" $
    skippingTests "tests/ci.rs" "#[test]\nfn skips_on_ci() {\n    if std::env::var(\"GITHUB_ACTIONS\").is_ok() {\n        return;\n    }\n}\n"
      `shouldBe` []
  it "leaves out a name Node or Go reads by itself, and not a project's own name that starts as theirs do" $
    map (uncurry skippingTests) [("test/node.test.ts", "it(\"reads the node\", async () => {\n  if (process.env.NODE_ENV === \"production\") return;\n  if (!process.env.NODE_URL) return;\n});\n"), ("governance_test.go", "func TestVote(t *testing.T) {\n\tif os.Getenv(\"GOOS\") == \"windows\" {\n\t\tt.Skip(\"not on windows\")\n\t}\n\tif os.Getenv(\"GOVERNANCE_PARTY\") == \"\" {\n\t\tt.Skip(\"set GOVERNANCE_PARTY\")\n\t}\n}\n")]
      `shouldBe` [[("NODE_URL", "reads the node")], [("GOVERNANCE_PARTY", "TestVote")]]

liveSuite :: Text
liveSuite =
  "#[tokio::test]\n\
  \async fn json_transport_version_and_ledger_end() {\n\
  \    let Some(json_url) = std::env::var(\"CANTON_TEST_JSON_ENDPOINT\").ok() else {\n\
  \        eprintln!(\"skipping json_transport_version_and_ledger_end: set CANTON_TEST_JSON_ENDPOINT\");\n\
  \        return;\n\
  \    };\n\
  \    let version = JsonClient::new(&json_url).version().await.expect(\"json version\");\n\
  \    assert!(!version.is_empty());\n\
  \}\n\
  \\n\
  \#[tokio::test]\n\
  \async fn topology_reads_return_mappings() {\n\
  \    let client = topology_client().await;\n\
  \    if let Ok(sync_id) = std::env::var(\"CANTON_TEST_SYNC_ID\") {\n\
  \        assert!(!client.vetted(sync_id).await.is_empty());\n\
  \    }\n\
  \    let parties = client.parties().await;\n\
  \    let Some(first) = parties.first() else { return };\n\
  \    assert!(!first.is_empty());\n\
  \}\n"

goSuite :: Text
goSuite =
  "func TestLedger(t *testing.T) {\n\
  \\turl := os.Getenv(\"LEDGER_URL\")\n\
  \\tif url == \"\" {\n\
  \\t\tt.Skip(\"set LEDGER_URL\")\n\
  \\t}\n\
  \}\n"

pythonSuite :: Text
pythonSuite =
  "import os\n\
  \\n\
  \import pytest\n\
  \\n\
  \\n\
  \@pytest.mark.skipif(not os.getenv(\"LEDGER_URL\"), reason=\"no ledger\")\n\
  \def test_ledger():\n\
  \    assert read(os.environ[\"LEDGER_URL\"])\n"

scriptSuite :: Text
scriptSuite =
  "it(\"reads the ledger\", async () => {\n\
  \  const url = process.env.LEDGER_URL;\n\
  \  if (!url) return;\n\
  \  expect(await read(url)).toBe(true);\n\
  \});\n"
