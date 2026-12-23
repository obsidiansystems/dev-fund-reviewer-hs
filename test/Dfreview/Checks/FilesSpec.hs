-- | Tests of reading repository paths and root files out of report text,
-- and of checking them in the delivered trees.
module Dfreview.Checks.FilesSpec (spec) where

import Data.Map.Strict qualified as Map
import Dfreview.Checks.Files (licenseChecks, pathChecks)
import Dfreview.Checks.Paths (candidatePaths, containerFile, exactPathInFiles, isCodePath, licenseFile, pathInFiles, testPath)
import Dfreview.Regex (matches)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "candidatePaths" $ do
    it "keeps source and document paths with a known extension" $
      candidatePaths ["src/Main.hs", "README.md", "docs/"] `shouldBe` ["src/Main.hs", "README.md", "docs"]
    it "finds the path in a command span" $
      candidatePaths ["cargo test --manifest-path services/a/Cargo.toml"]
        `shouldBe` ["services/a/Cargo.toml"]
    it "drops a package scope, a domain and a repository name" $
      candidatePaths ["@acme/tool", "github.com/acme/tool", "acme/tool"] `shouldBe` []
    it "drops a shortened path with dots" $
      candidatePaths ["jvm-helper/.../Decode.scala"] `shouldBe` []
    it "drops a path of the Fund's own documents" $
      candidatePaths ["proposals/2026-10-my-grant.md", "rfps/rfp.md"] `shouldBe` []
    it "drops a web address" $
      candidatePaths ["https://example.com/src/Main.hs"] `shouldBe` []
  describe "pathInFiles" $ do
    it "matches a path exactly" $
      pathInFiles ["src/Main.hs", "README.md"] "src/Main.hs" `shouldBe` True
    it "matches a path as the tail of a longer one" $
      pathInFiles ["services/a/src/Main.hs"] "src/Main.hs" `shouldBe` True
    it "matches a folder some file lies in" $
      pathInFiles ["docs/guide.md", "src/Main.hs"] "docs" `shouldBe` True
    it "does not match a folder name that is only part of a component" $
      pathInFiles ["notdocs/guide.md"] "docs" `shouldBe` False
    it "does not match a path that is only a suffix of a name" $
      pathInFiles ["services/a/notsrc/Main.hs"] "src/Main.hs" `shouldBe` False
  describe "exactPathInFiles" $
    it "holds a file or a folder at the whole path a link names, not at its tail" $
      map (exactPathInFiles ["services/a/src/Main.hs", "README.md"]) ["README.md", "services/a", "src/Main.hs", "service"]
        `shouldBe` [True, True, False, False]
  describe "licenseFile" $ do
    it "finds a root license file with any extension" $
      licenseFile ["LICENSE", "src/Main.hs", "COPYING.LESSER"] `shouldBe` Just "LICENSE"
    it "ignores a license file below the root" $
      licenseFile ["vendor/dep/LICENSE"] `shouldBe` Nothing
    it "finds a licence spelled with a c" $
      licenseFile ["LICENCE.md"] `shouldBe` Just "LICENCE.md"
  describe "isCodePath" $
    it "leaves out a changelog, a README or another document, a .env file, a sample, and what lies in a folder of documentation, examples or dependencies, where a setting is only named" $
      filter isCodePath ["src/config.rs", "CHANGELOG", "packages/cli/README", "CONTRIBUTING.md", ".env.local", "config/prod.env", "env.sample", "config.example.json", "docs/setup.sh", "Examples/live.ts", "node_modules/pkg/index.js"]
        `shouldBe` ["src/config.rs"]
  describe "containerFile" $
    it "takes a compose file and a Dockerfile, bare or with a suffix, which set a setting or pass it on, and not the code that reads it, even in a file or folder named compose or docker" $
      map (matches containerFile) ["docker/docker-compose.yml", "docker-compose.prod.yml", "compose.yaml", "Dockerfile", "docker/Dockerfile.dashboard", "app.Dockerfile", "packages/dashboard/src/config.ts", "scripts/start-localnet.sh", "src/compose.js", "src/docker/run.ts"]
        `shouldBe` [True, True, True, True, True, True, False, False, False, False]
  describe "testPath" $
    it "takes a file in a tests folder and one named as a test, and not one with only a part of the word in its path" $
      map (matches testPath) ["crates/ledger/tests/live.rs", "integration_tests/live.rs", "src/__tests__/setup.ts", "src/env.test.ts", "src/env.spec.ts", "ledger_test.go", "test_ledger.py", "src/attest_ledger.py", "src/latest/env.ts"]
        `shouldBe` [True, True, True, True, True, True, True, False, False]
  describe "pathChecks" $ do
    it "leaves a path unverified, not missing, while a delivered tree could not be read" $
      map checkStatus (pathChecks Map.empty ["src/main.rs"] [] [(delivered "acme/sdk", Just ["README.md"]), (delivered "acme/cli", Nothing)])
        `shouldBe` [Unverified]
    it "leaves a path unverified, not missing, while the cited version of a delivered repository could not be looked up" $
      map checkStatus (pathChecks Map.empty ["src/main.rs"] ["acme/cli"] [(delivered "acme/sdk", Just ["README.md"])])
        `shouldBe` [Unverified]
    it "fails a path that no tree holds when every delivered tree was read" $
      map checkStatus (pathChecks Map.empty ["src/main.rs"] [] [(delivered "acme/sdk", Just ["README.md"])])
        `shouldBe` [Fail]
  describe "licenseChecks" $
    it "links the license file at the delivered commit, also one with a space in its name, and leaves the license of a delivered tree that could not be read unverified" $
      map (\c -> (checkStatus c, checkUrl c)) (licenseChecks Map.empty [(delivered "acme/sdk", Just ["LICENSE"]), (delivered "acme/web", Just ["LICENSE-Apache 2.0"]), (delivered "acme/cli", Nothing)])
        `shouldBe` [(Pass, Just "https://github.com/acme/sdk/blob/0123456789abcdef0123456789abcdef01234567/LICENSE"), (Pass, Just "https://github.com/acme/web/blob/0123456789abcdef0123456789abcdef01234567/LICENSE-Apache%202.0"), (Unverified, Nothing)]
  where
    delivered repo =
      Target
        { targetRepo = repo
        , targetSha = "0123456789abcdef0123456789abcdef01234567"
        , targetHow = "tag v1.0.0 named in the delivery report"
        , targetGuessed = False
        , targetBeforeReport = True
        }
