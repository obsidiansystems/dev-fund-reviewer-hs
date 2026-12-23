-- | Tests of reading repository paths and root files out of report text,
-- and of checking them in the delivered trees.
module Dfreview.Checks.FilesSpec (spec) where

import Data.Map.Strict qualified as Map
import Dfreview.Checks.Files (licenseChecks, pathChecks)
import Dfreview.Checks.Paths (candidatePaths, exactPathInFiles, licenseFile, pathInFiles)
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
    it "keeps the dot that starts a folder's name, and drops the ./ in front of a path" $
      candidatePaths [".github/workflows/ci.yml", "./src/Main.hs"] `shouldBe` [".github/workflows/ci.yml", "src/Main.hs"]
    it "drops a pattern and a place on a server" $
      candidatePaths ["daml_lf*.proto", "src/test_?.rs", "packages/daml/main/**/Stream/", "/api/v1/openapi.json", "/v1/"] `shouldBe` []
    it "drops the brackets, quotes, comma and full stop around a path, and no dot that starts it" $
      candidatePaths ["(src/Main.hs).", "\"docs/guide.md\",", "(.github/workflows/ci.yml)"]
        `shouldBe` ["src/Main.hs", "docs/guide.md", ".github/workflows/ci.yml"]
    it "drops a path that leads out of the repository, and a file under .well-known" $
      candidatePaths ["../src/Main.hs", ".well-known/security.txt"] `shouldBe` []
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
    it "counts a document named in lower case with no folder that a tree holds, and leaves those it lacks unverified rather than missing, also one ending in .markdown or .TXT" $
      map checkStatus (pathChecks Map.empty ["scheme.md", "setup.md", "version.txt", "guide.markdown", "notes.TXT"] [] [(delivered "acme/sdk", Just ["docs/scheme.md"])])
        `shouldBe` [Pass, Unverified]
    it "still takes for missing a document that starts with a capital or lies in a folder, and a file that is no document" $
      map checkDetail (pathChecks Map.empty ["README.md", "CHANGELOG.md", "Änderungen.md", "docs/guide.md", "main.rs", "version.txt"] [] [(delivered "acme/sdk", Just ["README.md"])])
        `shouldBe` [ "README.md found in acme/sdk at 0123456789ab."
                   , "The delivery report names CHANGELOG.md, Änderungen.md, docs/guide.md and main.rs, which are not in acme/sdk at 0123456789ab."
                   , "The delivery report names version.txt, which no delivered tree holds; such a document may be one a deployment serves or a build writes."
                   ]
    it "lists a document named in lower case with no folder among the paths not known while a delivered tree could not be read" $
      map checkDetail (pathChecks Map.empty ["version.txt"] [] [(delivered "acme/sdk", Just ["README.md"]), (delivered "acme/cli", Nothing)])
        `shouldBe` ["The delivery report names version.txt, which is not in acme/sdk at 0123456789ab; the delivered code of acme/cli could not be read."]
    it "counts a path that a tree holds also while another delivered tree could not be read" $
      map checkStatus (pathChecks Map.empty ["README.md", "src/main.rs"] [] [(delivered "acme/sdk", Just ["README.md"]), (delivered "acme/cli", Nothing)])
        `shouldBe` [Pass, Unverified]
    it "names with a found path only the trees that hold one" $
      map checkDetail (pathChecks Map.empty ["proto/version.go"] [] [(delivered "acme/sdk", Just ["proto/version.go"]), (delivered "acme/cli", Just ["README.md"])])
        `shouldBe` ["proto/version.go found in acme/sdk at 0123456789ab."]
    it "names with the found paths each tree that holds any of them, and no other" $
      map checkDetail (pathChecks Map.empty ["proto/version.go", "src/main.rs"] [] [(delivered "acme/sdk", Just ["proto/version.go"]), (delivered "acme/cli", Just ["src/main.rs"]), (delivered "acme/docs", Just ["README.md"])])
        `shouldBe` ["proto/version.go and src/main.rs found in acme/sdk at 0123456789ab and acme/cli at 0123456789ab."]
  describe "licenseChecks" $
    it "leaves the license of a delivered tree that could not be read unverified" $
      map checkStatus (licenseChecks Map.empty [(delivered "acme/cli", Nothing)]) `shouldBe` [Unverified]
  where
    delivered repo =
      Target
        { targetRepo = repo
        , targetSha = "0123456789abcdef0123456789abcdef01234567"
        , targetHow = "tag v1.0.0 named in the delivery report"
        , targetGuessed = False
        , targetBeforeReport = True
        }
