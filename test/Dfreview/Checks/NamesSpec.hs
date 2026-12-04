-- | Tests of reading the settings a README tells users to set.
module Dfreview.Checks.NamesSpec (spec) where

import Data.Text (Text)
import Dfreview.Checks.Names (settingNames)
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = describe "settingNames" $ do
  it "reads exports and assignments in code blocks, and names in a variable table" $
    settingNames readme
      `shouldBe` ["API_TOKEN", "DATABASE_URL", "DEBUG", "RPC_URL"]
  it "drops names every program has" $
    settingNames "```\nexport PATH=/usr/bin\n```\n" `shouldBe` []
  it "reads a name from a code span outside a code block" $
    settingNames "Run `export GRANT_TOKEN=abc` first." `shouldBe` ["GRANT_TOKEN"]
  it "does not read a table about something else" $
    settingNames "| Release | Date |\n| --- | --- |\n| `VERSION_TAG` | today |\n"
      `shouldBe` []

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
