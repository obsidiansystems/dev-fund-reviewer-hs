-- | Tests of reading the settings a README and a delivery report tell users
-- to set, and of checking them and the names the delivered tests need.
module Dfreview.Checks.NamesSpec (spec) where

import Data.Aeson (Value (..))
import Data.Char (isAlphaNum)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Checks.Names (Readme (..), assignedNames, firstReads, holdsWord, nameChecks, namesVerdict, reportVerdict, settingNames, settingsRead, undocumented, unreadVerdict, usesAsSetting)
import Dfreview.Checks.TestInput (checkingCode, outcome, sdk)
import Dfreview.Config.Rules (Rule (..))
import Dfreview.StandIn (commentAddress)
import Dfreview.Types.Check (Check (..), Severity (..), Status (..))
import Dfreview.Types.Milestone (ReportComment (..), Target (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "nameChecks" $ do
    it "links the delivered code beside the README's settings that it reads, and the report beside those of the report" $
      map checkUrl . fst
        <$> checkingCode nameChecks [reportBody (comment "LEDGER_URL")] [(sdk, [("README.md", "Set `LEDGER_URL`.\n"), configFile])] (const (404, Null))
        `shouldReturn` [Just "https://github.com/acme/sdk/tree/0123456789abcdef", Just (commentAddress 7 1)]
    it "checks the README's settings, the report's and those a test skips without, and only the report's where the README could not be read" $ do
      let readBy = "The delivery report's settings are read by the code: LEDGER_URL in config.ts of acme/sdk."
      checksWith "Set `LEDGER_URL`.\n" "LEDGER_URL"
        `shouldReturn` [ (Pass, "The README's settings are read by the code: LEDGER_URL in config.ts.")
                       , (Fail, "CANTON_TEST_PARTY is needed by 1 test of pay.test.ts (pays), and neither the README nor the delivery report names it. Without it the test skips or stops early, so a reader who follows those docs does not run it.")
                       , (Pass, readBy)
                       ]
      checksWith "Set `LEDGER_URL` and `TEST_PARTY`.\n" "LEDGER_URL"
        `shouldReturn` [ (Fail, "README.md line 1 tells users to set TEST_PARTY, which the delivered code reads with the prefix CANTON_ that the README leaves out.")
                       , (Pass, "The README's other settings are read by the code: LEDGER_URL in config.ts.")
                       , (Pass, readBy)
                       ]
      checksWith "\0" "LEDGER_URL"
        `shouldReturn` [ (Unverified, "README.md could not be read, so its settings and those the tests need were not checked.")
                       , (Pass, readBy)
                       ]
      checksWith "Set `LEDGER_URL`.\n" "TEST_PARTY"
        `shouldReturn` [ (Pass, "The README's settings are read by the code: LEDGER_URL in config.ts.")
                       , (Fail, "The delivery report tells users to set TEST_PARTY, which the delivered code does not name.")
                       ]
      checksWith "Set `LEDGER_URL`.\n" "CANTON_TEST_PARTY"
        `shouldReturn` [ (Pass, "The README's settings are read by the code: LEDGER_URL in config.ts.")
                       , (Pass, "The delivery report's settings are read by the code: CANTON_TEST_PARTY in pay.test.ts of acme/sdk.")
                       ]
    it "checks a name that the README only mentions, where the code reads from the environment a longer one that ends in it" $
      checksWith "The live test skips without `TEST_PARTY`.\n" "LEDGER_URL"
        `shouldReturn` [ (Fail, "README.md line 1 tells users to set TEST_PARTY, which the delivered code reads with the prefix CANTON_ that the README leaves out.")
                       , (Pass, "The delivery report's settings are read by the code: LEDGER_URL in config.ts of acme/sdk.")
                       ]
    it "checks a name that the README only mentions, where a Python test looks for it in the whole environment" $ do
      let mention = ("README.md", "The live tests run only with `RUN_LIVE`.\n")
          test = ("test_pay.py", "@pytest.mark.skipif(\"RUN_LIVE\" not in os.environ, reason=\"needs a node\")\ndef test_pays():\n    pay()\n")
      checksOf [(sdk, [mention, configFile, test])] "LEDGER_URL"
        `shouldReturn` [ (Pass, "The README's settings are read by the code: RUN_LIVE in test_pay.py.")
                       , (Pass, "The delivery report's settings are read by the code: LEDGER_URL in config.ts of acme/sdk.")
                       ]
    it "looks for the report's settings in every delivered repository, and for the names the tests need also in one without a README" $
      checksOf [(sdk, [payTest]), (sdk{targetRepo = "acme/cli"}, [configFile])] "LEDGER_URL"
        `shouldReturn` [ (Fail, "CANTON_TEST_PARTY is needed by 1 test of pay.test.ts (pays), and neither the README nor the delivery report names it. Without it the test skips or stops early, so a reader who follows those docs does not run it.")
                       , (Pass, "The delivery report's settings are read by the code: LEDGER_URL in config.ts of acme/cli.")
                       ]
    it "counts a folder of examples for the settings its programs read, not for what its tests skip without or for a longer name in place of an unread setting" $ do
      checksOf [(sdk, [("README.md", "Set `PAY_AMOUNT`.\n"), ("examples/pay.ts", "const amount = process.env.PAY_AMOUNT;\n"), ("examples/pay.test.ts", snd payTest)])] "PAY_AMOUNT"
        `shouldReturn` [ (Pass, "The README's settings are read by the code: PAY_AMOUNT in examples/pay.ts.")
                       , (Pass, "The delivery report's settings are read by the code: PAY_AMOUNT in examples/pay.ts of acme/sdk.")
                       ]
      checksOf [(sdk, [("README.md", "Set `TEST_PARTY`.\n"), ("examples/pay.ts", "const party = process.env.PAY_TEST_PARTY;\n"), payTest])] "CANTON_TEST_PARTY"
        `shouldReturn` [ (Fail, "README.md line 1 tells users to set TEST_PARTY, which the delivered code reads with the prefix CANTON_ that the README leaves out.")
                       , (Pass, "The delivery report's settings are read by the code: CANTON_TEST_PARTY in pay.test.ts of acme/sdk.")
                       ]
    it "leaves out a name that the README gives no value and does not tell users to set, and that the code does not use as a setting: a constant, an error code, and the end of a name that the README gives with a placeholder" $ do
      let others = "A round ends after `MAX_STEP_FAILURES` failures or at `NO_SIGNING_KEY`. Each member (`P{N}_MEMBER_PARTY_ID`) is there before, so no `MEMBER_PARTY_ID` is allocated.\n"
          constants = ("consts.ts", "export const MAX_STEP_FAILURES = 5;\nexport const NO_KEY = 'NO_SIGNING_KEY';\n")
          saysOf readmeWords = checksOf [(sdk, [("README.md", readmeWords <> others), configFile, constants])] "LEDGER_URL"
          ofReport = (Pass, "The delivery report's settings are read by the code: LEDGER_URL in config.ts of acme/sdk.")
      saysOf "" `shouldReturn` [ofReport]
      mapM saysOf ["Set `LEDGER_URL`. ", "The node is at `LEDGER_URL`. "]
        `shouldReturn` replicate 2 [(Pass, "The README's settings are read by the code: LEDGER_URL in config.ts."), ofReport]
      mapM saysOf ["Set `LEDGER_TOKEN=...`. ", "Set `LEDGER_TOKEN`. "]
        `shouldReturn` replicate 2 [(Fail, "README.md line 1 tells users to set LEDGER_TOKEN, which the delivered code does not name."), ofReport]
    it "leaves out a name the report sets for a toolchain" $
      checksOf [(sdk, [configFile])] "CARGO_TARGET_DIR" `shouldReturn` []
  describe "settingNames" settingNamesSpec
  describe "settingsRead" $ do
    it "gives each name a program reads from the environment once, in the order of the text, and none that a toolchain or every program has" $
      settingsRead "let url = env::var(\"LEDGER_URL\")?;\nlet dir = env::var(\"CARGO_MANIFEST_DIR\")?;\nlet home = env::var(\"HOME\")?;\nlet party = env::var(\"LEDGER_PARTY\")?;\nlet again = env::var(\"LEDGER_URL\")?;\n"
        `shouldBe` ["LEDGER_URL", "LEDGER_PARTY"]
    it "gives a name that a program hands to a function of its own for the environment, and none that such a function sets" $ do
      settingsRead "fn env(key: &str) -> Result<String> {\n    std::env::var(key)\n}\nlet url = env(\"LEDGER_URL\")?;\nlet party = env(\n    \"LEDGER_PARTY\")?;" `shouldBe` ["LEDGER_URL", "LEDGER_PARTY"]
      concatMap settingsRead ["requireEnv('LEDGER_URL')", "mustGetenv(\"LEDGER_PARTY\")", "env_or(\"LEDGER_PORT\", 80)"] `shouldBe` ["LEDGER_URL", "LEDGER_PARTY", "LEDGER_PORT"]
      concatMap settingsRead ["monkeypatch.setenv(\"LEDGER_URL\", url)", "unsetEnv('LEDGER_URL')", "envelope(\"ledger\")", "required(\"LEDGER_URL\")"] `shouldBe` []
    it "gives a name that Scala, Haskell and dotenvy in Rust look up, and none that is given to a word which only runs over the letters env" $ do
      map settingsRead ["sys.env.get(\"LEDGER_URL\")", "sys.env.getOrElse(\"LEDGER_URL\", url)", "url <- lookupEnv \"LEDGER_URL\"", "dotenvy::var(\"LEDGER_URL\")?"] `shouldBe` replicate 4 ["LEDGER_URL"]
      concatMap settingsRead ["setEnv \"LEDGER_URL\" url", "envelope(\"TRANSFER\")", "tokenValue(\"USDC\")"] `shouldBe` []
    it "gives no name that a program only sets or takes away, for itself or for one that it starts, and still one that it reads beside that" $ do
      concatMap
        settingsRead
        [ "process.env.LEDGER_URL = url;\ndelete process.env.LEDGER_URL;"
        , "process.env['LEDGER_URL'] = url;"
        , "Bun.env.LEDGER_URL = url;"
        , "import.meta.env.LEDGER_URL = url;"
        , "os.environ[\"LEDGER_URL\"] = url\ndel os.environ[\"LEDGER_URL\"]"
        , "monkeypatch.delenv(\"LEDGER_URL\")"
        , "os.putenv(\"LEDGER_URL\", url)"
        , "vi.stubEnv('LEDGER_URL', url);"
        , "container.with_env(\"LEDGER_URL\", url)"
        , "Command::new(\"pay\")\n    .env(\"LEDGER_URL\", url)\n    .env_remove(\"LEDGER_PARTY\")"
        ]
        `shouldBe` []
      map
        settingsRead
        [ "process.env.LEDGER_URL = process.env.LEDGER_URL ?? url;"
        , "if (process.env.LEDGER_URL === url) {"
        , "process.env.LEDGER_URL ||= url;"
        , "val url = sys.env(\"LEDGER_URL\")"
        , "Command::new(\"pay\").env(\"URL\", env::var(\"LEDGER_URL\")?)"
        , "settingFromEnv(\"LEDGER_URL\")"
        ]
        `shouldBe` replicate 6 ["LEDGER_URL"]
  describe "assignedNames" $
    it "reads from a delivery report only the names it gives a value, not a constant it names in a code span" $
      assignedNames "Set `CANTON_TEST_REQUIRE_LIVE=1` and the suites fail instead of skipping. A bump changes the `PACKAGE_ID` constant.\n"
        `shouldBe` ["CANTON_TEST_REQUIRE_LIVE"]
  describe "holdsWord" $
    it "finds a name only as a whole word, case and all, not inside a longer name" $
      map (holdsWord "BSC_RPC") ["const rpc = process.env.SOON_BSC_RPC", "const rpc = process.env.bsc_rpc", "const rpc = process.env.BSC_RPC"]
        `shouldBe` [False, False, True]
  describe "usesAsSetting" $ do
    it "finds a name in quotes after a word with env in it, as a field of the environment or of settings, and after a dollar" $ do
      let used =
            [ "let url = env::var(\"LEDGER_URL\")?;"
            , "#[arg(long, env = \"LEDGER_URL\")]"
            , "const url = process.env['LEDGER_URL'];"
            , "url <- lookupEnv \"LEDGER_URL\""
            , "const url = import.meta.env.LEDGER_URL;"
            , "const url = process.env?.LEDGER_URL;"
            , "const { LEDGER_URL, LEDGER_TOKEN } = process.env;"
            , "const { LEDGER_URL } = Bun.env;"
            , "const { LEDGER_URL } = import.meta.env;"
            , "const url = appConfig.LEDGER_URL;"
            , "url = settings.LEDGER_URL"
            , "proxy: { target: values.LEDGER_URL }"
            , "curl \"$LEDGER_URL/v2/version\""
            , "url=${LEDGER_URL:-http://localhost:5011}"
            , "address = ${?LEDGER_URL}"
            , "\tcurl $(LEDGER_URL)"
            ]
      filter (not . usesAsSetting "LEDGER_URL") used `shouldBe` []
    it "finds none in a constant, an error code, a list of names in quotes, a JavaScript string that gives a constant's value, or a longer name" $ do
      let held =
            [ "pub const MAX_STEP_FAILURES: u32 = 5;"
            , "if failures >= consts::MAX_STEP_FAILURES {"
            , "throw new StepError(ErrorCode.MAX_STEP_FAILURES)"
            , "[\"NO_ENV\", \"MAX_STEP_FAILURES\"]"
            , "`gave up after ${MAX_STEP_FAILURES} failures`"
            , "echo $MAX_STEP_FAILURES_SEEN"
            ]
      filter (usesAsSetting "MAX_STEP_FAILURES") held `shouldBe` []
  describe "firstReads" $ do
    it "names a file that is no test before a test that holds a name, as one that checks the name is dropped" $
      firstReads secretFiles ["CANTON_AUTH_SECRET"]
        `shouldBe` [("CANTON_AUTH_SECRET", Just "scripts/mint-token.mjs")]

    it "names a source file that holds a name before a workflow that holds it in a comment" $
      firstReads sdkFiles ["CANTON_TEST_ENDPOINT"]
        `shouldBe` [("CANTON_TEST_ENDPOINT", Just "crates/canton-admin/tests/live.rs")]

    it "names a test that reads a name before a program in a folder of examples that reads it too, and such a program before a compose file that sets the name" $ do
      let payFiles =
            [ ("docker-compose.yml", "      PAY_AMOUNT: 5\n")
            , ("examples/pay.ts", "const url = process.env.LEDGER_URL;\nconst amount = process.env.PAY_AMOUNT;\n")
            , ("test/live.test.ts", "const url = process.env.LEDGER_URL;\n")
            ]
      firstReads payFiles ["LEDGER_URL", "PAY_AMOUNT"]
        `shouldBe` [("LEDGER_URL", Just "test/live.test.ts"), ("PAY_AMOUNT", Just "examples/pay.ts")]

    it "names a test that reads a name before a compose file that sets it" $
      firstReads [("docker-compose.yml", "      LEDGER_URL: http://ledger:5011\n"), ("test/live.test.ts", "const url = process.env.LEDGER_URL;\n")] ["LEDGER_URL"]
        `shouldBe` [("LEDGER_URL", Just "test/live.test.ts")]

    it "passes over a file that writes a name short beside a read of its longer form, as a skip message does, for a later file that holds it" $
      firstReads shortFiles ["CLIENT_ID", "PARTY"]
        `shouldBe` [("CLIENT_ID", Just "docker-compose.yml"), ("PARTY", Nothing)]

    it "names the source file that reads a name before a Dockerfile and a compose file that pass it on, and such a file before a workflow that names it in a comment where no source file holds the name" $
      firstReads walletFiles ["WALLET_GATEWAY_URL", "WALLET_PORT"]
        `shouldBe` [("WALLET_GATEWAY_URL", Just "packages/dashboard/src/config.ts"), ("WALLET_PORT", Just "docker/docker-compose.yml")]

    it "names a file that reads a name and its longer form" $
      firstReads [("src/client.ts", "const id = process.env.CANTON_TEST_CLIENT_ID ?? process.env.CLIENT_ID;\n")] ["CLIENT_ID"]
        `shouldBe` [("CLIENT_ID", Just "src/client.ts")]
  describe "undocumented" $
    it "leaves out a name the docs hold, one that ends in a name they ask for, one every program has, and every name where one of the docs could not be read" $
      [filter (undocumented (Just "Run the live suite with `CANTON_TEST_ENDPOINT` set." : others) ["PARTY", "TOKEN_URL"]) ["CANTON_TEST_JSON_ENDPOINT", "COUNTERPARTY", "CANTON_TEST_PARTY", "CANTON_TEST_ENDPOINT", "CI"] | others <- [[], [Nothing]]]
        `shouldBe` [["CANTON_TEST_JSON_ENDPOINT", "COUNTERPARTY"], []]
  describe "namesVerdict" $ do
    it "passes the settings the code reads by the file that holds them" $
      map checkDetail (namesVerdict Map.empty "acme/sdk" "README" [("CANTON_TEST_ENDPOINT", Just "crates/canton-admin/tests/live.rs"), ("CANTON_TEST_PARTY", Just "crates/canton-ledger/tests/live.rs"), ("CANTON_TEST_TOKEN_URL", Just "crates/canton-admin/tests/live.rs")])
        `shouldBe` ["The README's settings are read by the code: CANTON_TEST_ENDPOINT and CANTON_TEST_TOKEN_URL in crates/canton-admin/tests/live.rs; CANTON_TEST_PARTY in crates/canton-ledger/tests/live.rs."]

    it "names the settings of the files that hold fewest and counts the others in the file that holds them where all the names would not fit in a fold, as for the README of a Rust SDK" $
      map checkDetail (namesVerdict Map.empty "acme/sdk" "README" sdkSettings)
        `shouldBe` ["The README's settings are read by the code: CANTON_TEST_JSON_ENDPOINT and CANTON_TEST_PARTY in crates/canton-ledger/tests/live.rs; CANTON_ENDPOINT and CANTON_TOKEN in crates/canton-core/src/localnet.rs; the other 10 in crates/canton-admin/tests/live.rs."]

    it "counts the names in more of the files that hold most where the names of all files but one would not fit" $
      map checkDetail (namesVerdict Map.empty "acme/sdk" "README" (sdkSettings <> [("CANTON_TEST_LEDGER_" <> n, Just "crates/canton-ledger/tests/live.rs") | n <- map (T.pack . show) [1 .. 9 :: Int]]))
        `shouldBe` ["The README's settings are read by the code: CANTON_ENDPOINT and CANTON_TOKEN in crates/canton-core/src/localnet.rs; the other 11 in crates/canton-ledger/tests/live.rs and 10 in crates/canton-admin/tests/live.rs."]

    it "gives only the count of the names in their one file where they would not fit" $
      map checkDetail (namesVerdict Map.empty "acme/sdk" "README" [(name, Just "crates/canton-admin/tests/live.rs") | (name, _) <- sdkSettings])
        `shouldBe` ["The README's settings are read by the code: 14 in crates/canton-admin/tests/live.rs."]

    it "gives only the count of files where even each file with its count would not fit" $
      map checkDetail (namesVerdict Map.empty "acme/sdk" "README" [("SETTING_" <> n, Just ("crates/part-" <> n <> "/src/config.rs")) | n <- map (T.pack . show) [1 .. 20 :: Int]])
        `shouldBe` ["The README's settings are read by the code, in 20 files."]

    it "says that the delivered code does not name a setting no source file holds" $
      map checkDetail (namesVerdict Map.empty "Delivery report" "delivery report" [("LEDGER_URL", Just "src/config.rs of acme/sdk"), ("LEDGER_TOKEN", Nothing)])
        `shouldBe` ["The delivery report tells users to set LEDGER_TOKEN, which the delivered code does not name."]
  describe "reportVerdict" $
    it "gives no check with no delivered repository or where the code of one was not read, marks the check where a commit it read is a guess, and links the comment that names a setting the code does not, or any setting when the code names them all" $ do
      let marks trees unresolved = map checkAtGuess (reportVerdict Map.empty trees unresolved [] [("LEDGER_URL", Just "src/config.rs of acme/sdk")])
      [marks [] [], marks [(sdk, Just []), (sdk, Nothing)] [], marks [(sdk, Just [])] ["acme/cli"], marks [(sdk, Just [])] [], marks [(sdk, Just []), (sdk{targetGuessed = True}, Just [])] []]
        `shouldBe` [[], [], [], [False], [True]]
      let links = map checkUrl . reportVerdict Map.empty [(sdk, Just [])] [] (map comment ["LEDGER_URL", "LEDGER_TOKEN"])
      map links [[("LEDGER_URL", Just "src/config.rs of acme/sdk"), ("LEDGER_PARTY", Nothing), ("LEDGER_TOKEN", Nothing)], [("LEDGER_TOKEN", Just "src/config.rs of acme/sdk")]]
        `shouldBe` [[Just "#LEDGER_TOKEN"], [Just "#LEDGER_TOKEN"]]
  describe "unreadVerdict" $ do
    let rules = Map.singleton "MS-NAMES" (Rule{ruleId = "MS-NAMES", ruleSeverity = Major, ruleTitle = "Settings"})
        verdict envReads = unreadVerdict rules sdk (Readme "README.md" "# SDK\n\nLive tests read `CANTON_TEST_ENDPOINT` / `CANTON_TEST_TOKEN_URL` / `PARTY` / `LICENSING_PKG`.\n") envReads

    it "gives the README's line and the prefix with which the code reads each of the names it does not, or the names it reads in their place, and keeps the rule's severity" $ do
      let unread = [("PARTY", Nothing), ("LICENSING_PKG", Nothing)]
      map (\c -> (checkDetail c, checkSeverity c)) (verdict ["CANTON_TEST_ENDPOINT", "CANTON_TEST_PARTY", "CANTON_TEST_LICENSING_PKG"] unread <> verdict ["CANTON_TEST_PARTY"] unread)
        `shouldBe` [ ("README.md line 3 tells users to set PARTY and LICENSING_PKG, which the delivered code reads with the prefix CANTON_TEST_ that the README leaves out.", Major)
                   , ("README.md line 3 tells users to set PARTY and LICENSING_PKG, which the delivered code does not name; it reads CANTON_TEST_PARTY.", Major)
                   ]
      map checkUrl (verdict [] unread) `shouldBe` [Just "https://github.com/acme/sdk/blob/0123456789abcdef/README.md?plain=1#L3"]

    it "passes the settings the code reads beside the finding, by the file that holds them" $
      map checkDetail (verdict ["CANTON_TEST_ENDPOINT", "CANTON_TEST_TOKEN_URL", "CANTON_TEST_PARTY"] [("CANTON_TEST_ENDPOINT", Just "crates/canton-admin/tests/live.rs"), ("CANTON_TEST_TOKEN_URL", Just "crates/canton-admin/tests/live.rs"), ("PARTY", Nothing)])
        `shouldBe` [ "README.md line 3 tells users to set PARTY, which the delivered code reads with the prefix CANTON_TEST_ that the README leaves out."
                   , "The README's other settings are read by the code: CANTON_TEST_ENDPOINT and CANTON_TEST_TOKEN_URL in crates/canton-admin/tests/live.rs."
                   ]

    it "ends the names the code reads in place of the others with how many more than three there are, where no one prefix gives them all" $ do
      let clientNames = ["CANTON_TEST_CLIENT_ID", "CANTON_TEST_ADMIN_CLIENT_ID", "CANTON_TEST_CLIENT_SECRET"]
          detail envReads = map checkDetail (unreadVerdict rules sdk (Readme "README.md" "# SDK\n\nSet `CLIENT_ID` / `CLIENT_SECRET` / `PARTY` / `LICENSING_PKG`.\n") envReads [("CLIENT_ID", Nothing), ("CLIENT_SECRET", Nothing), ("PARTY", Nothing), ("LICENSING_PKG", Nothing)])
      detail (clientNames <> ["CANTON_TEST_ADMIN_CLIENT_SECRET", "CANTON_TEST_PARTY"])
        `shouldBe` ["README.md line 3 tells users to set CLIENT_ID, CLIENT_SECRET, PARTY and LICENSING_PKG, which the delivered code does not name; it reads CANTON_TEST_CLIENT_ID, CANTON_TEST_ADMIN_CLIENT_ID, CANTON_TEST_CLIENT_SECRET and 2 more."]
      detail clientNames
        `shouldBe` ["README.md line 3 tells users to set CLIENT_ID, CLIENT_SECRET, PARTY and LICENSING_PKG, which the delivered code does not name; it reads CANTON_TEST_CLIENT_ID, CANTON_TEST_ADMIN_CLIENT_ID and CANTON_TEST_CLIENT_SECRET."]

    it "gives the line of each setting the code does not name, where they are on more than one, and links the first of these lines" $
      map (\c -> (checkDetail c, checkUrl c)) (unreadVerdict rules sdk (Readme "README.md" "# Adapters\n\n```\nETHEREUM_RPC=\"...\"\nBSC_RPC=\"...\"\nPOLYGON_RPC=\"...\"\n```\n") [] [("ETHEREUM_RPC", Just "utils/rpc.js"), ("POLYGON_RPC", Nothing), ("BSC_RPC", Nothing)])
        `shouldBe` [ ("README.md tells users to set POLYGON_RPC (line 6) and BSC_RPC (line 5), which the delivered code does not name.", Just "https://github.com/acme/sdk/blob/0123456789abcdef/README.md?plain=1#L5")
                   , ("The README's other settings are read by the code: ETHEREUM_RPC in utils/rpc.js.", Just "https://github.com/acme/sdk/tree/0123456789abcdef")
                   ]

    it "gives no line for a setting that no line of the README holds as a word" $
      map (\c -> (checkDetail c, checkUrl c)) (concatMap (unreadVerdict rules sdk (Readme "README.md" "Set `BSC_RPC`.\n") []) [[("PARTY", Nothing)], [("PARTY", Nothing), ("BSC_RPC", Nothing)]])
        `shouldBe` [ ("README.md tells users to set PARTY, which the delivered code does not name.", Just "https://github.com/acme/sdk/blob/0123456789abcdef/README.md")
                   , ("README.md tells users to set PARTY and BSC_RPC (line 1), which the delivered code does not name.", Just "https://github.com/acme/sdk/blob/0123456789abcdef/README.md?plain=1#L1")
                   ]

-- | What 'nameChecks' says of a delivery with this README, a file that
-- reads a setting, a test that skips without another and a file that is no
-- text, whose report gives this setting a value.
checksWith :: Text -> Text -> IO [(Status, Text)]
checksWith readmeWords = checksOf [(sdk, [("README.md", readmeWords), configFile, ("logo.ts", "\0"), payTest])]

-- | What 'nameChecks' says of these repositories, each with its files,
-- whose report gives this setting a value.
checksOf :: [(Target, [(FilePath, Text)])] -> Text -> IO [(Status, Text)]
checksOf delivered asked = map outcome . fst <$> checkingCode nameChecks [reportBody (comment asked)] delivered (const (404, Null))

-- | A comment of the delivery report that gives this setting a value.
comment :: Text -> ReportComment
comment name = ReportComment{reportId = 1, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "#" <> name, reportBody = "Set `" <> name <> "=...`."}

-- | A source file that reads a setting.
configFile :: (FilePath, Text)
configFile = ("config.ts", "export const url = process.env.LEDGER_URL;\n")

-- | A test that skips without a setting.
payTest :: (FilePath, Text)
payTest = ("pay.test.ts", "test('pays', () => {\n  if (!process.env.CANTON_TEST_PARTY) return;\n});\n")

settingNamesSpec :: Spec
settingNamesSpec = do
  -- the names of a README where the code reads each word of it from the environment
  let namesOf text = settingNames [] (T.split (\c -> not (isAlphaNum c || c == '_')) text) text
  it "reads exports and assignments in code blocks, and names in a variable table" $
    namesOf readme
      `shouldBe` ["API_TOKEN", "DATABASE_URL", "DEBUG", "RPC_URL"]
  it "drops names every program has" $
    namesOf "```\nexport PATH=/usr/bin\n```\n" `shouldBe` []
  it "reads the names an export gives without values, on the lines a backslash joins" $
    namesOf "```bash\nexport LEDGER_API_URL ADMIN_PARTY \\\n  PORT\nDOTENV_CONFIG_PATH=/dev/null pnpm start\n```\n"
      `shouldBe` ["LEDGER_API_URL", "ADMIN_PARTY", "PORT", "DOTENV_CONFIG_PATH"]
  it "does not join a line that ends in a backslash to the fence that closes its code block" $
    namesOf "```bash\ncargo build --release \\\n```\n\n```bash\nexport LEDGER_URL=http://localhost:5011\n```\n"
      `shouldBe` ["LEDGER_URL"]
  it "joins the lines and reads the table of a README whose lines end as on Windows" $
    namesOf "```bash\r\nexport LEDGER_API_URL \\\r\n  PORT\r\n```\r\n\r\n| Variable | Meaning |\r\n| --- | --- |\r\n| `RPC_URL` | the node to use |\r\n"
      `shouldBe` ["LEDGER_API_URL", "PORT", "RPC_URL"]
  it "reads a name from a code span outside a code block" $
    namesOf "Run `export GRANT_TOKEN=abc` first." `shouldBe` ["GRANT_TOKEN"]
  it "reads each name of a variable table's first cell, as a cell that gives two of them, parted by a comma or a slash, and none of a cell that holds other words or of an empty row" $
    namesOf "| Variable | What it gates |\n|---|---|\n| `CANTON_TEST_ADMIN_ENDPOINT` | topology reads |\n| | |\n| `CANTON_TEST_ADMIN_CLIENT_ID`, `CANTON_TEST_ADMIN_CLIENT_SECRET` | party-admin RPCs |\n| `CANTON_HOST` / `CANTON_PORT` | the participant node |\n| `LOG_FORMAT` (optional) | json or text |\n"
      `shouldBe` ["CANTON_TEST_ADMIN_ENDPOINT", "CANTON_TEST_ADMIN_CLIENT_ID", "CANTON_TEST_ADMIN_CLIENT_SECRET", "CANTON_HOST", "CANTON_PORT"]
  it "does not read a table about something else" $
    namesOf "| Release | Date |\n| --- | --- |\n| `VERSION_TAG` | today |\n"
      `shouldBe` []
  it "does not read a single word in capitals at a list's end or beside one setting name" $
    namesOf "Set `CANTON_TEST_ENDPOINT` / `PARTY`, and `DEBUG`, `LEDGER_URL`.\n"
      `shouldBe` ["CANTON_TEST_ENDPOINT", "LEDGER_URL"]
  it "reads a single word in capitals that a list parted by commas gives between two setting names" $
    namesOf "Set `LEDGER_URL`, `PARTY`, `LEDGER_TOKEN` and run the suite.\n"
      `shouldBe` ["LEDGER_URL", "PARTY", "LEDGER_TOKEN"]
  it "reads names that stand alone in code spans, and a single word a list gives between two of them, as the README of a Rust SDK lists them" $
    namesOf "- **Live integration tests** run against a participant node when `CANTON_TEST_ENDPOINT` (and, for authenticated tests, `CANTON_TEST_TOKEN_URL` / `CLIENT_ID` / `CLIENT_SECRET` / `PARTY` / `LICENSING_PKG`; for admin, `CANTON_TEST_ADMIN_ENDPOINT` / `ADMIN_CLIENT_ID` / `ADMIN_CLIENT_SECRET`) are set; otherwise they skip.\n"
      `shouldBe` ["CANTON_TEST_ENDPOINT", "CANTON_TEST_TOKEN_URL", "CLIENT_ID", "CLIENT_SECRET", "PARTY", "LICENSING_PKG", "CANTON_TEST_ADMIN_ENDPOINT", "ADMIN_CLIENT_ID", "ADMIN_CLIENT_SECRET"]
  it "leaves out a name alone in a code span that the code does not use as a setting, but not one that it gives a value" $
    settingNames ["url=$LEDGER_URL", "pub const MAX_STEP_FAILURES: u32 = 5;"] [] "Set `LEDGER_URL` and `LEDGER_TOKEN=...`. A round ends after `MAX_STEP_FAILURES` failures or at `NO_SIGNING_KEY`.\n"
      `shouldBe` ["LEDGER_TOKEN", "LEDGER_URL"]
  it "reads a name that the README only mentions where the code uses it as a setting, or reads it or a longer one that ends in it from the environment" $ do
    let mentioned = "The node is at `LEDGER_URL`, for the client `CLIENT_ID` of `PARTY_ID`.\n"
    settingNames ["url=$LEDGER_URL"] ["CANTON_TEST_CLIENT_ID", "PARTY_ID"] mentioned `shouldBe` ["LEDGER_URL", "CLIENT_ID", "PARTY_ID"]
    settingNames ["const LEDGER_URL = 5;"] ["CLIENT_ID_PATH"] mentioned `shouldBe` []
  it "keeps a name that the README tells users to set or calls an environment variable, though the code does not use it" $
    settingNames [] [] "Set the `LEDGER_URL`, `LEDGER_TOKEN` and\n`LEDGER_PARTY`. The environment variable `LEDGER_USER` is optional, and `LEDGER_CODE` is an error.\n"
      `shouldBe` ["LEDGER_URL", "LEDGER_TOKEN", "LEDGER_PARTY", "LEDGER_USER"]
  it "keeps a name where the words that tell users to set it stand after it or over its list, though the code does not use it" $
    settingNames [] [] "The `LEDGER_URL` environment variable names the node, and `LEDGER_TOKEN` must be set to its key. `MAX_ROUNDS` is set to 3.\n\nTo pay:\n\n1. Set these variables:\n   - `LEDGER_PARTY`: the party\n     that pays\n\n   - **`LEDGER_USER`**: the user\n\nThe limits:\n\n- `MAX_ENV_SIZE`: of the environment\n- `MAX_STEP_FAILURES`: 5\n"
      `shouldBe` ["LEDGER_URL", "LEDGER_TOKEN", "LEDGER_PARTY", "LEDGER_USER"]
  it "reads the names of a list about variables whose items are numbered with a full stop or a bracket" $
    [settingNames [] [] ("The variables:\n\n1" <> mark <> " `LEDGER_URL`: the node\n2" <> mark <> " `LEDGER_TOKEN`: its key\n") | mark <- [".", ")"]]
      `shouldBe` replicate 2 ["LEDGER_URL", "LEDGER_TOKEN"]
  it "leaves out names a toolchain reads by itself" $
    namesOf "Run `RUST_LOG=debug CARGO_TARGET_DIR=/tmp/target cargo test` with `JAVA_HOME` set.\n" `shouldBe` []
  it "keeps a name in each other form of words that tells users to set it, though the code does not use it" $ do
    let one =
          [ "Export your `LEDGER_URL`."
          , "Set the variable `LEDGER_URL`."
          , "Set **`LEDGER_URL`** to the node."
          , "`LEDGER_URL` needs to be set."
          , "`LEDGER_URL` should be set."
          , "The tests need `LEDGER_URL` to be set."
          , "They run when `LEDGER_URL` is set."
          , "Run the tests with `LEDGER_URL` set."
          , "Run the tests with `LEDGER_URL`\nset."
          ]
        two =
          [ "Set both `LEDGER_URL` and `LEDGER_TOKEN`."
          , "The env vars `LEDGER_URL` / `LEDGER_TOKEN`."
          , "They skip when `LEDGER_URL` or `LEDGER_TOKEN` are not set."
          ]
    map (settingNames [] []) one `shouldBe` (["LEDGER_URL"] <$ one)
    map (settingNames [] []) two `shouldBe` (["LEDGER_URL", "LEDGER_TOKEN"] <$ two)
  it "leaves out the folder cargo gives a build script, which a README names in prose" $
    namesOf "A build script writes the bindings into `OUT_DIR`, and the crate includes them from there.\n" `shouldBe` []

sdkFiles :: [(FilePath, Text)]
sdkFiles =
  [ (".github/workflows/ci.yml", "      # Live tests skip without\n      # CANTON_TEST_ENDPOINT.\n      - run: cargo test --workspace --all-features\n")
  , ("crates/canton-admin/tests/live.rs", "fn endpoint() -> Option<String> {\n    std::env::var(\"CANTON_TEST_ENDPOINT\").ok()\n}\n")
  ]

shortFiles :: [(FilePath, Text)]
shortFiles =
  [ ("test/live.test.ts", "const id = process.env.CANTON_TEST_CLIENT_ID; const party = process.env.CANTON_TEST_PARTY; if (!id) console.log('skipped: set CLIENT_ID and PARTY');")
  , ("docker-compose.yml", "CLIENT_ID: ${CLIENT_ID}")
  ]

sdkSettings :: [(Text, Maybe Text)]
sdkSettings =
  [ ("CANTON_TEST_REQUIRE_LIVE", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_ENDPOINT", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_JSON_ENDPOINT", Just "crates/canton-ledger/tests/live.rs")
  , ("CANTON_TEST_TOKEN_URL", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_CLIENT_ID", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_CLIENT_SECRET", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_PARTY", Just "crates/canton-ledger/tests/live.rs")
  , ("CANTON_TEST_LICENSING_PKG", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_ADMIN_ENDPOINT", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_ADMIN_CLIENT_ID", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_ADMIN_CLIENT_SECRET", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_TEST_SYNC_ID", Just "crates/canton-admin/tests/live.rs")
  , ("CANTON_ENDPOINT", Just "crates/canton-core/src/localnet.rs")
  , ("CANTON_TOKEN", Just "crates/canton-core/src/localnet.rs")
  ]

walletFiles :: [(FilePath, Text)]
walletFiles =
  [ (".github/workflows/e2e.yml", "      # WALLET_PORT is consumed by docker/docker-compose.yml.\n      - run: docker compose -f docker/docker-compose.yml up -d\n")
  , ("docker/Dockerfile.dashboard", "ARG WALLET_GATEWAY_URL=http://localhost:3030\nENV WALLET_GATEWAY_URL=${WALLET_GATEWAY_URL}\n")
  , ("docker/docker-compose.yml", "      args:\n        WALLET_GATEWAY_URL: ${WALLET_GATEWAY_URL}\n        WALLET_PORT: ${WALLET_PORT:-8080}\n")
  , ("packages/dashboard/src/config.ts", "export const gatewayUrl = import.meta.env.WALLET_GATEWAY_URL ?? 'http://localhost:3030';\n")
  ]

secretFiles :: [(FilePath, Text)]
secretFiles =
  [ ("dapp/frontend/src/utils/env.test.ts", "expect(parseEnv({ ...DEFAULTS, CANTON_AUTH_SECRET: 'unsafe' })).toEqual(DEFAULTS)\n")
  , ("scripts/mint-token.mjs", "const secret = process.env.CANTON_AUTH_SECRET\n")
  ]

readme :: Text
readme =
  "# Tool\n\
  \\n\
  \Set these:\n\
  \\n\
  \```bash\n\
  \export API_TOKEN=secret\n\
  \DATABASE_URL=postgres://localhost/tool ./run\n\
  \```\n\
  \\n\
  \| Variable | Meaning |\n\
  \| --- | --- |\n\
  \| `RPC_URL` | the node to use |\n\
  \| `PATH` | ignored |\n\
  \\n\
  \Inline `export DEBUG=1` turns logging on.\n"
