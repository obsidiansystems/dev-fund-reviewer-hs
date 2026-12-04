-- | Tests of reading repository paths and root files out of report text.
module Dfreview.Checks.FilesSpec (spec) where

import Dfreview.Checks.Paths (candidatePaths, licenseFile, pathInFiles)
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
  describe "licenseFile" $ do
    it "finds a root license file with any extension" $
      licenseFile ["LICENSE", "src/Main.hs", "COPYING.LESSER"] `shouldBe` Just "LICENSE"
    it "ignores a license file below the root" $
      licenseFile ["vendor/dep/LICENSE"] `shouldBe` Nothing
    it "finds a licence spelled with a c" $
      licenseFile ["LICENCE.md"] `shouldBe` Just "LICENCE.md"
