-- | Tests of reading the settings a README tells users to set.
module Dfreview.Checks.NamesSpec (spec) where

import Data.Text (Text)
import Dfreview.Checks.Names (holdsWord, settingNames)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "settingNames" settingNamesSpec
  describe "holdsWord" $
    it "finds a name only as a whole word, case and all, not inside a longer name" $
      map (holdsWord "BSC_RPC") ["const rpc = process.env.SOON_BSC_RPC", "const rpc = process.env.bsc_rpc", "const rpc = process.env.BSC_RPC"]
        `shouldBe` [False, False, True]

settingNamesSpec :: Spec
settingNamesSpec = do
  it "reads exports and assignments in code blocks, and names in a variable table" $
    settingNames readme
      `shouldBe` ["API_TOKEN", "DATABASE_URL", "DEBUG", "RPC_URL"]
  it "drops names every program has" $
    settingNames "```\nexport PATH=/usr/bin\n```\n" `shouldBe` []
  it "reads the names an export gives without values, on the lines a backslash joins" $
    settingNames "```bash\nexport LEDGER_API_URL ADMIN_PARTY \\\n  PORT\nDOTENV_CONFIG_PATH=/dev/null pnpm start\n```\n"
      `shouldBe` ["LEDGER_API_URL", "ADMIN_PARTY", "PORT", "DOTENV_CONFIG_PATH"]
  it "does not join a line that ends in a backslash to the fence that closes its code block" $
    settingNames "```bash\ncargo build --release \\\n```\n\n```bash\nexport LEDGER_URL=http://localhost:5011\n```\n"
      `shouldBe` ["LEDGER_URL"]
  it "reads a name from a code span outside a code block" $
    settingNames "Run `export GRANT_TOKEN=abc` first." `shouldBe` ["GRANT_TOKEN"]
  it "reads each name of a variable table's first cell, as a cell that gives two of them" $
    settingNames "| Variable | What it gates |\n|---|---|\n| `CANTON_TEST_ADMIN_ENDPOINT` | topology reads |\n| `CANTON_TEST_ADMIN_CLIENT_ID`, `CANTON_TEST_ADMIN_CLIENT_SECRET` | party-admin RPCs |\n"
      `shouldBe` ["CANTON_TEST_ADMIN_ENDPOINT", "CANTON_TEST_ADMIN_CLIENT_ID", "CANTON_TEST_ADMIN_CLIENT_SECRET"]
  it "does not read a table about something else" $
    settingNames "| Release | Date |\n| --- | --- |\n| `VERSION_TAG` | today |\n"
      `shouldBe` []
  it "does not read a single word in capitals at a list's end or beside one setting name" $
    settingNames "Set `CANTON_TEST_ENDPOINT` / `PARTY`, and `DEBUG`, `LEDGER_URL`.\n"
      `shouldBe` ["CANTON_TEST_ENDPOINT", "LEDGER_URL"]
  it "reads names that stand alone in code spans, and a single word a list gives between two of them, as the README of a Rust SDK lists them" $
    settingNames "- **Live integration tests** run against a participant node when `CANTON_TEST_ENDPOINT` (and, for authenticated tests, `CANTON_TEST_TOKEN_URL` / `CLIENT_ID` / `CLIENT_SECRET` / `PARTY` / `LICENSING_PKG`; for admin, `CANTON_TEST_ADMIN_ENDPOINT` / `ADMIN_CLIENT_ID` / `ADMIN_CLIENT_SECRET`) are set; otherwise they skip.\n"
      `shouldBe` ["CANTON_TEST_ENDPOINT", "CANTON_TEST_TOKEN_URL", "CLIENT_ID", "CLIENT_SECRET", "PARTY", "LICENSING_PKG", "CANTON_TEST_ADMIN_ENDPOINT", "ADMIN_CLIENT_ID", "ADMIN_CLIENT_SECRET"]
  it "leaves out names a toolchain reads by itself" $
    settingNames "Run `RUST_LOG=debug cargo test` with `JAVA_HOME` set.\n" `shouldBe` []
  it "leaves out the folder cargo gives a build script, which a README names in prose" $
    settingNames "A build script writes the bindings into `OUT_DIR`, and the crate includes them from there.\n" `shouldBe` []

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
