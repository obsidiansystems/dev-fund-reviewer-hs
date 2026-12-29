-- | Tests of finding the delivered tests that skip or stop early without a
-- name.
module Dfreview.Checks.TestReadsSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.TestReads (Skip (..), envNames, skippingTests, testsVerdict)
import Dfreview.Config.Rules (Rule (..))
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..))
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "envNames" $
    it "gives the name of each form in which Rust, Node, Bun, Vite, Python and Go read a variable, and none for one that Vite itself sets, a name put together at run time or a value looked for in a variable" $
      envNames "env::var(\"V_1\") env::var_os(\"V_2\") process.env.V_3 process.env?.V_4 process.env['V_5'] process.env?.[\"V_6\"] Bun.env.V_7 Bun.env[\"V_8\"] import.meta.env.V_9 import.meta.env.BASE_URL import.meta.env.MODE import.meta.env.DEV import.meta.env.PROD import.meta.env.SSR \"MAINNET\" in os.environ[\"V_10\"] \"TESTNET\" in os.environ.get('V_11') os.getenv(\"V_12\") os.Getenv(\"V_13\") os.LookupEnv(\"V_14\") \"V_15\" not in os.environ \"V_16\" in os.environ process.env[prefix + \"V_17\"]"
        `shouldBe` ["V_" <> T.pack (show n) | n <- [1 .. 16 :: Int]]
  describe "skippingTests" skippingSpec
  describe "testsVerdict" $ do
    it "leads with the name the tests need, links the line of its first read at the delivered commit, keeps the rule's severity and has the code of a name the docs leave out" $ do
      let found = testsVerdict rules sdk [Skip "CANTON_TEST_JSON_ENDPOINT" "crates/canton-ledger/tests/live.rs" line test | (line, test) <- [(3, "json_transport_version_and_ledger_end"), (14, "json_bad_token_is_an_http_error")]]
      map checkDetail found
        `shouldBe` ["CANTON_TEST_JSON_ENDPOINT is needed by 2 tests of crates/canton-ledger/tests/live.rs (json_transport_version_and_ledger_end, json_bad_token_is_an_http_error), and neither the README nor the delivery report names it. Without it they skip or stop early, so a reader who follows those docs does not run them."]
      map checkUrl found `shouldBe` [Just "https://github.com/acme/sdk/blob/0123456789abcdef/crates/canton-ledger/tests/live.rs?plain=1#L3"]
      map checkSeverity found `shouldBe` [Major]
      map checkCode found `shouldBe` [Just Undocumented]
    it "counts the tests by file where naming them would not fit in a finding's line, and in all at a guessed commit, whose check a fold shows" $ do
      let skips = [Skip name ("crates/ledger/tests/" <> T.unpack file <> ".rs") 1 ("a_test_that_needs_a_running_participant_node_and_a_party_" <> file) | (name, files) <- [("LEDGER_URL", ["submit", "stream", "query", "admin"]), ("LEDGER_TOKEN", ["submit", "stream", "query"])], file <- files]
      map checkDetail (testsVerdict Map.empty sdk skips <> testsVerdict Map.empty sdk{targetGuessed = True} skips)
        `shouldBe` [ "LEDGER_URL is needed by 1 test of crates/ledger/tests/submit.rs and 1 test of crates/ledger/tests/stream.rs and 1 test of crates/ledger/tests/query.rs and 1 test of crates/ledger/tests/admin.rs; LEDGER_TOKEN is needed by 1 test of crates/ledger/tests/submit.rs and 1 test of crates/ledger/tests/stream.rs and 1 test of crates/ledger/tests/query.rs, and neither the README nor the delivery report names them. Without them they skip or stop early, so a reader who follows those docs does not run them."
                   , "LEDGER_URL and LEDGER_TOKEN are needed by 4 tests in 4 files, and neither the README nor the delivery report names them. Without them they skip or stop early, so a reader who follows those docs does not run them."
                   ]
    it "says that one test does not run without the names it needs, which stand together, and that one name is needed by the tests it counts in all" $
      map checkDetail (testsVerdict Map.empty sdk [Skip name "tests/live.rs" 1 "reads_the_ledger" | name <- ["LEDGER_URL", "LEDGER_TOKEN"]] <> testsVerdict Map.empty sdk{targetGuessed = True} [Skip "LEDGER_URL" ("crates/ledger/tests/suite_" <> show n <> ".rs") 1 "reads_the_ledger" | n <- [1 .. 9 :: Int]])
        `shouldBe` [ "LEDGER_URL and LEDGER_TOKEN are needed by 1 test of tests/live.rs (reads_the_ledger), and neither the README nor the delivery report names them. Without them the test skips or stops early, so a reader who follows those docs does not run it."
                   , "LEDGER_URL is needed by 9 tests in 9 files, and neither the README nor the delivery report names it. Without it they skip or stop early, so a reader who follows those docs does not run them."
                   ]
  where
    rules = Map.singleton "MS-NAMES" (Rule{ruleId = "MS-NAMES", ruleSeverity = Major, ruleTitle = "Settings"})
    sdk = Target{targetRepo = "acme/sdk", targetSha = "0123456789abcdef", targetHow = "release v1.0.0 named in the delivery report", targetGuessed = False, targetBeforeReport = True, targetAlsoNamed = []}

skippingSpec :: Spec
skippingSpec = do
  it "finds a Rust test that returns early without a name, by the line that reads it, and not one that reads a name it can do without" $
    skippingTests "crates/canton-ledger/tests/live.rs" liveSuite
      `shouldBe` [Skip "CANTON_TEST_JSON_ENDPOINT" "crates/canton-ledger/tests/live.rs" 3 "json_transport_version_and_ledger_end"]
  it "reads a method of a Go suite that returns, an async Python test that skips with a reason and a TypeScript test that returns null, each name once and none in a comment" $
    map (uncurry skippingTests) [("ledger_test.go", goSuite), ("tests/test_ledger.py", pythonSuite), ("test/ledger.test.ts", scriptSuite)]
      `shouldBe` [[Skip "LEDGER_URL" "ledger_test.go" 2 "TestLedger"], [Skip "LEDGER_URL" "tests/test_ledger.py" 8 "test_ledger"], [Skip "LEDGER_URL" "test/ledger.test.ts" 3 "reads the ledger"]]
  it "reads a Rust test under two attributes that returns a unit result, and neither a read in a comment nor one in a function that is no test" $
    skippingTests "tests/live.rs" "#[tokio::test]\n#[ignore]\nasync fn reads_the_ledger() -> Result<(), Error> {\n    // env::var(\"LEDGER_TOKEN\")\n    let Ok(url) = env::var(\"LEDGER_URL\") else { return Ok(()) };\n    read(&url).await\n}\n\nfn party() -> Option<String> {\n    let Ok(party) = env::var(\"LEDGER_PARTY\") else { return None };\n    Some(party)\n}\n"
      `shouldBe` [Skip "LEDGER_URL" "tests/live.rs" 5 "reads_the_ledger"]
  it "reads a Go test that looks a name up, a Python mark over several lines and a TypeScript test that runs on a condition, and neither Go's TestMain nor a Python or a Go file that is no test" $
    map (uncurry skippingTests) [("ledger_test.go", "func TestMain(m *testing.M) {\n\tif os.Getenv(\"LEDGER_URL\") == \"\" {\n\t\treturn\n\t}\n\tos.Exit(m.Run())\n}\n\nfunc TestParty(t *testing.T) {\n\tif _, ok := os.LookupEnv(\"LEDGER_PARTY\"); !ok {\n\t\tt.SkipNow()\n\t}\n}\n"), ("test_ledger.py", "@pytest.mark.skipif(\n    os.environ.get(\"LEDGER_URL\") is None,\n    reason=\"no ledger\",\n)\ndef test_ledger():\n    assert read()\n"), ("test/ledger.test.ts", "it.runIf(process.env.LEDGER_URL)(\"reads the ledger\", async () => {\n  expect(await read()).toBe(true);\n});\n"), ("src/ledger.py", pythonSuite), ("ledger.go", goSuite)]
      `shouldBe` [[Skip "LEDGER_PARTY" "ledger_test.go" 9 "TestParty"], [Skip "LEDGER_URL" "test_ledger.py" 2 "test_ledger"], [Skip "LEDGER_URL" "test/ledger.test.ts" 1 "reads the ledger"], [], []]
  it "reads a Rust test with a comment under its attribute and its body opened on a line of its own, and a Python test that closes a list before it skips" $
    map (uncurry skippingTests) [("tests/live.rs", "#[test]\n// needs a ledger\nfn reads_the_ledger()\n{\n    let Ok(url) = env::var(\"LEDGER_URL\") else { return };\n    assert!(read(&url));\n}\n"), ("tests/test_ledger.py", "def test_ledger():\n    urls = [\n        os.environ.get(\"LEDGER_URL\"),\n    ]\n    if not urls[0]:\n        pytest.skip(\"no ledger\")\n")]
      `shouldBe` [[Skip "LEDGER_URL" "tests/live.rs" 5 "reads_the_ledger"], [Skip "LEDGER_URL" "tests/test_ledger.py" 3 "test_ledger"]]
  it "reads a test on one line and one with a blank line before it returns, and no function whose only attribute marks no test" $
    map (uncurry skippingTests) [("tests/live.rs", "#[test]\nfn pays() { if env::var(\"LEDGER_URL\").is_err() { return; } }\n\n#[allow(dead_code)]\nfn token() {\n    if env::var(\"LEDGER_TOKEN\").is_err() {\n        return;\n    }\n}\n"), ("ledger_test.go", "func TestLedger(t *testing.T) {\n\turl := os.Getenv(\"LEDGER_URL\")\n\n\tif url == \"\" {\n\t\treturn\n\t}\n}\n")]
      `shouldBe` [[Skip "LEDGER_URL" "tests/live.rs" 2 "pays"], [Skip "LEDGER_URL" "ledger_test.go" 2 "TestLedger"]]
  it "reads a test inside a Rust module, and each test of a describe block by its own lines alone" $
    map (uncurry skippingTests) [("src/ledger.rs", "#[cfg(test)]\nmod tests {\n    use super::*;\n\n    #[test]\n    fn reads_the_ledger() {\n        let Ok(url) = env::var(\"LEDGER_URL\") else { return };\n        assert!(read(&url));\n    }\n}\n"), ("test/ledger.test.ts", "describe(\"ledger\", () => {\n  it(\"connects\", async () => {\n    await connect(process.env.LEDGER_URL);\n  });\n  it.skipIf(!process.env.LEDGER_TOKEN)(\"signs\", async () => {\n    await sign();\n  });\n});\n")]
      `shouldBe` [[Skip "LEDGER_URL" "src/ledger.rs" 7 "reads_the_ledger"], [Skip "LEDGER_TOKEN" "test/ledger.test.ts" 5 "signs"]]
  it "gives a read in a test inside another test to the inner one alone" $
    skippingTests "test/ledger.test.ts" "test(\"ledger\", () => {\n  it(\"connects\", async () => {\n    if (!process.env.LEDGER_URL) return;\n  });\n});\n"
      `shouldBe` [Skip "LEDGER_URL" "test/ledger.test.ts" 3 "connects"]
  it "reads no file of another language" $
    skippingTests "scripts/live.sh" scriptSuite `shouldBe` []
  it "leaves out a name a CI service sets" $
    skippingTests "tests/ci.rs" "#[test]\nfn skips_on_ci() {\n    if std::env::var(\"GITHUB_ACTIONS\").is_ok() {\n        return;\n    }\n}\n"
      `shouldBe` []
  it "reads no function of a Go or a Python test file that is not named as a test" $
    map (uncurry skippingTests) [("ledger_test.go", "func dial(t *testing.T) *Ledger {\n\turl := os.Getenv(\"LEDGER_URL\")\n\tif url == \"\" {\n\t\tt.Skip(\"no ledger\")\n\t}\n\treturn open(url)\n}\n"), ("tests/test_ledger.py", "def ledger_url():\n    if not os.getenv(\"LEDGER_URL\"):\n        return None\n    return os.environ[\"LEDGER_URL\"]\n")]
      `shouldBe` [[], []]
  it "counts a name handed to a function that skips without it, also through one function more, for the test that calls it, and none under a condition" $
    skippingTests "ledger_test.go" "func envOrSkip(t *testing.T, key string) string {\n\tvalue := os.Getenv(key)\n\tif value == \"\" {\n\t\tt.Skipf(\"set %s\", key)\n\t}\n\treturn value\n}\n\nfunc ledgerURL(t *testing.T) string {\n\treturn envOrSkip(t, \"LEDGER_URL\")\n}\n\nfunc TestParty(t *testing.T) {\n\turl := ledgerURL(t)\n\tparty := envOrSkip(t, \"LEDGER_PARTY\")\n\topen(url).read(party)\n}\n\nfunc TestLive(t *testing.T) {\n\tif !testing.Short() {\n\t\tledgerURL(t)\n\t}\n}\n"
      `shouldBe` [Skip "LEDGER_PARTY" "ledger_test.go" 15 "TestParty", Skip "LEDGER_URL" "ledger_test.go" 10 "TestParty"]
  it "takes each of these ways in which Go, Python and Rust write that such a function finds no value" $ do
    let go found = ("ledger_test.go", "func need(t *testing.T, key string) {\n\tif " <> found <> " {\n\t\tt.Skip(\"set it\")\n\t}\n}\n\nfunc TestLedger(t *testing.T) {\n\tneed(t, \"LEDGER_URL\")\n}\n")
        python found = ("tests/test_ledger.py", "def need(name):\n    if " <> found <> ":\n        pytest.skip(\"set it\")\n\ndef test_ledger():\n    need(\"LEDGER_URL\")\n")
        rust found = ("tests/ledger.rs", "fn need(name: &str) {\n    " <> found <> " {\n        return;\n    };\n}\n\n#[test]\nfn ledger() {\n    need(\"LEDGER_URL\");\n}\n")
    map (map skipName . uncurry skippingTests) (map go ["os.Getenv(key) == \"\"", "_, ok := os.LookupEnv(key); !ok"] <> map python ["not os.getenv(name)", "os.environ.get(name) is None", "not os.environ.get(name, '')"] <> map rust ["if env::var(name).is_err()", "if env::var(&name).is_err()", "if env::var_os(name).is_none()", "let Ok(_) = env::var(name) else", "let Some(_) = env::var_os(name)\n        .map(PathBuf::from)\n    else"])
      `shouldBe` replicate 10 ["LEDGER_URL"]
  it "counts a name handed to a function that returns without it only for a test that does nothing else" $
    skippingTests "tests/bindings.rs" "fn check(dar: &str) {\n    let Ok(path) = env::var(dar) else {\n        return;\n    };\n    assert!(read(&path));\n}\n\n#[test]\nfn amulet() {\n    check(\n        \"AMULET_DAR\",\n    );\n}\n\n#[test]\nfn wallet() {\n    check(\"WALLET_DAR\");\n    assert!(open());\n}\n"
      `shouldBe` [Skip "AMULET_DAR" "tests/bindings.rs" 10 "amulet"]
  it "counts no name that a CI service sets, and none handed to a function that skips where the name is set or that looks up another, or within an expression" $
    skippingTests "tests/test_ledger.py" "def need(name):\n    if not os.getenv(name):\n        pytest.skip(f\"set {name}\")\n\ndef unless(name):\n    if os.getenv(name):\n        pytest.skip(f\"unset {name}\")\n\ndef load(path):\n    for name in lines(path):\n        if not os.getenv(name):\n            pytest.skip(f\"set {name}\")\n\ndef test_ledger():\n    need(\"GITHUB_TOKEN\")\n    unless(\"FAST_TESTS\")\n    load(\"LEDGER_NAMES\")\n    url = cached or need(\"CACHE_URL\")\n    need(\"LEDGER_URL\")\n"
      `shouldBe` [Skip "LEDGER_URL" "tests/test_ledger.py" 19 "test_ledger"]
  it "leaves out a name Node or Go reads by itself, and not a project's own name that starts as theirs do" $
    map (uncurry skippingTests) [("test/node.test.ts", "it(\"reads the node\", async () => {\n  if (process.env.NODE_ENV === \"production\") return;\n  if (!process.env.NODE_URL) return;\n});\n"), ("governance_test.go", "func TestVote(t *testing.T) {\n\tif os.Getenv(\"GOOS\") == \"windows\" {\n\t\tt.Skip(\"not on windows\")\n\t}\n\tif os.Getenv(\"GOVERNANCE_PARTY\") == \"\" {\n\t\tt.Skip(\"set GOVERNANCE_PARTY\")\n\t}\n}\n")]
      `shouldBe` [[Skip "NODE_URL" "test/node.test.ts" 3 "reads the node"], [Skip "GOVERNANCE_PARTY" "governance_test.go" 5 "TestVote"]]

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
  "func (s *LedgerSuite) TestLedger() {\n\
  \\turl := os.Getenv(\"LEDGER_URL\")\n\
  \\tif url == \"\" {\n\
  \\t\treturn\n\
  \\t}\n\
  \}\n"

pythonSuite :: Text
pythonSuite =
  "import os\n\
  \\n\
  \import pytest\n\
  \\n\
  \\n\
  \async def test_ledger():\n\
  \    # os.environ[\"LEDGER_TOKEN\"]\n\
  \    if not os.getenv(\"LEDGER_URL\"):\n\
  \        pytest.skip(reason=\"no ledger\")\n\
  \    assert read(os.environ[\"LEDGER_URL\"])\n"

scriptSuite :: Text
scriptSuite =
  "test(\"reads the ledger\", async () => {\n\
  \  /* process.env.LEDGER_TOKEN */\n\
  \  if (!process.env.LEDGER_URL) return null;\n\
  \  if (!(await isUp(process.env.LEDGER_URL))) return null;\n\
  \  expect(await read(process.env.LEDGER_URL)).toBe(true);\n\
  \});\n"
