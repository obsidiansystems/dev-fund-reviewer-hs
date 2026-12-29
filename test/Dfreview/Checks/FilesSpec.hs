-- | Tests of reading repository paths and root files out of report text,
-- and of checking them in the delivered trees.
module Dfreview.Checks.FilesSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Bifunctor (bimap)
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Files (askedNote, fileChecks, heldByNone, looseChecks, pathChecks, servedAnswer, servedAt, servedChecks)
import Dfreview.Checks.Input (CheckInput (..), targetUrl)
import Dfreview.Checks.Paths (candidatePaths, containerFile, exactPathInFiles, examplePath, isCodePath, isReadme, libraryName, licenseFiles, linkedPlace, looseNames, mayBeBuilt, mayBeServed, pathInFiles, pathLabels, pathNames, programFile, testPath)
import Dfreview.Checks.TestInput (checkingCode, outcome, sdk)
import Dfreview.Http (Response (..))
import Dfreview.Regex (matches)
import Dfreview.StandIn (Answers, Call (..))
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), findingId)
import Dfreview.Types.Milestone (Target (..))
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "candidatePaths" $ do
    it "keeps source and document paths with a known extension" $
      candidatePaths ["src/Main.hs", "README.md", "guide.rst", "docs/index.adoc", "flake.nix", "kit.cabal", "docs/"] `shouldBe` ["src/Main.hs", "README.md", "guide.rst", "docs/index.adoc", "flake.nix", "kit.cabal", "docs"]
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
    it "drops a name that is only the ending of many files' names, and no file whose name is short or starts with a dot" $
      candidatePaths [".md", "_test.go", ".test.ts", ".spec.ts", ".d.ts", "mint_test.go", "test.ts", ".golangci.yml"]
        `shouldBe` ["mint_test.go", "test.ts", ".golangci.yml"]
    it "drops a path that leads out of the repository, and a file under .well-known" $
      candidatePaths ["../src/Main.hs", ".well-known/security.txt"] `shouldBe` []
  describe "mayBeBuilt" $
    it "takes a file in a folder that a build or an install writes, at any depth and in any letter case, and such a folder itself, but no path where such a name is only part of another" $
      map mayBeBuilt ["node_modules/pkg/index.js", "apps/web/Build/index.html", "apps/web/out", "src/build.rs", "src/layout/page.ts"]
        `shouldBe` [True, True, True, False, False]
  describe "looseNames" $
    it "gives once each folder with no slash at the end and each pattern that start at a folder at the root, and no candidate path, repository, feature, function, version, folder below another or pattern with over three wildcards" $
      looseNames ["pkg/crypto/key.go", "src/lib/a.rs", ".github/workflows/ci.yml", "README.md"] ["go vet ./pkg/crypto", "pkg/crypto", ".github/workflows", "src/**/*.rs", "src/l?b/", "src/*/**/*.rs", "src/*/*/*/*.rs", "src/lib/", "src/lib", "src/lib/a.rs", "acme/sdk", "tokio/full", "pkg/crypto.Sign", "pkg/cli@1.2.0", "lib/a", "*.rs", "src"]
        `shouldBe` ["pkg/crypto", ".github/workflows", "src/**/*.rs", "src/l?b", "src/*/**/*.rs"]
  describe "pathNames" $
    it "gives the words that may be paths with no ./ before them and no slash at their end, and drops a web address" $
      pathNames "go vet ./pkg/crypto/ https://acme.example/docs/" `shouldBe` ["go", "vet", "pkg/crypto"]
  describe "pathLabels" $ do
    it "gives with its line each label that names its link's file or folder, the end of its path or a folder it lies in, and none that names another path or whose link leads to no file" $
      pathLabels (T.intercalate "\n\n" [link "App.js" "blob/main/src/App.js", link "./src/lib/" "tree/main/src/lib", link "src" "blob/main/src/App.js", link "src/lib" "tree/main", link "App.js" "releases", link "src/App.js and src/Main.js" "blob/main/src/App.js"])
        `shouldBe` [(1, "App.js"), (3, "./src/lib/"), (5, "src")]
    it "gives a label with the link's repository in front of the path, and none with another repository there" $
      pathLabels (T.intercalate "\n\n" [link "acme/sdk/src/lib/" "tree/main/src/lib", link "acme/cli/src/lib/" "tree/main/src/lib"])
        `shouldBe` [(1, "acme/sdk/src/lib/")]
  describe "linkedPlace" $
    it "gives the file or the folder that an address leads to, its repository in front, and nothing for an address that leads to neither" $
      map linkedPlace ["https://github.com/acme/sdk/blob/main/src/App.js", "https://github.com/acme/sdk/tree/main/src/lib/", "https://github.com/acme/sdk/releases"]
        `shouldBe` [Just "acme/sdk/src/App.js", Just "acme/sdk/src/lib", Nothing]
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
    it "takes ** in a pattern for any folders, or none, * for a part of one name and ? for one character of it" $ do
      let held = pathInFiles ["src/a/b/Main.hs", "src/Lib.hs"]
      filter (not . held) ["src/**/Main.hs", "src/**/Lib.hs", "src/a/**", "src/*.hs", "src/L?b.hs", "a/*"] `shouldBe` []
      filter held ["src/*/Main.hs", "src/?.hs", "lib/**/Main.hs", "src/*.rs"] `shouldBe` []
  describe "exactPathInFiles" $
    it "holds a file or a folder at the whole path a link names, not at its tail" $
      map (exactPathInFiles ["services/a/src/Main.hs", "README.md"]) ["README.md", "services/a", "src/Main.hs", "service"]
        `shouldBe` [True, True, False, False]
  describe "licenseFiles" $ do
    it "finds a root license file with any extension" $
      licenseFiles ["LICENSE", "src/Main.hs", "COPYING.LESSER"] `shouldBe` ["LICENSE", "COPYING.LESSER"]
    it "ignores a license file below the root" $
      licenseFiles ["vendor/dep/LICENSE"] `shouldBe` []
    it "finds a licence spelled with a c" $
      licenseFiles ["LICENCE.md"] `shouldBe` ["LICENCE.md"]
  describe "isCodePath" $ do
    it "leaves out a changelog, a README or another document, a .env file, a sample, and what lies in a folder of documentation or dependencies, where a setting is only named" $
      filter isCodePath ["src/config.rs", "CHANGELOG", "packages/cli/README", "CONTRIBUTING.md", ".env.local", "config/prod.env", "env.sample", "config.example.json", "docs/setup.sh", "node_modules/pkg/index.js"]
        `shouldBe` ["src/config.rs"]
    it "takes of a folder of examples only the programs, which a reader sets the settings to run" $ do
      filter isCodePath ["crates/token/examples/transfer.rs", "Examples/live.ts", "example/run.sh", "examples/config.yaml", "examples/pay/.env.local", "examples/README.md", "docs/examples/live.ts"]
        `shouldBe` ["crates/token/examples/transfer.rs", "Examples/live.ts", "example/run.sh"]
      let programs = ["pay.go", "pay.py", "pay.js", "pay.mjs", "pay.cts", "pay.jsx", "pay.tsx", "Pay.java", "Pay.kt", "Pay.scala", "Pay.cs", "Pay.hs"]
      filter (isCodePath . ("examples/" <>)) (programs <> ["pay.json", "pay.toml", "pay.css"]) `shouldBe` programs
  describe "programFile" $
    it "takes a source file by its ending, whatever its case, and not a document, a data file or an archive" $
      map (matches programFile) ["tests/live.rs", "tests/Live.TSX", "tests/statement.pdf", "tests/ledger.json", "tests/ledger.dar"]
        `shouldBe` [True, True, False, False, False]
  describe "containerFile" $
    it "takes a compose file and a Dockerfile, bare or with a suffix, which set a setting or pass it on, and not the code that reads it, even in a file or folder named compose or docker" $
      map (matches containerFile) ["docker/docker-compose.yml", "docker-compose.prod.yml", "compose.yaml", "Dockerfile", "docker/Dockerfile.dashboard", "app.Dockerfile", "packages/dashboard/src/config.ts", "scripts/start-localnet.sh", "src/compose.js", "src/docker/run.ts"]
        `shouldBe` [True, True, True, True, True, True, False, False, False, False]
  describe "testPath" $
    it "takes a file in a tests folder and one named as a test, and not one with only a part of the word in its path" $
      map (matches testPath) ["crates/ledger/tests/live.rs", "integration_tests/live.rs", "src/__tests__/setup.ts", "src/env.test.ts", "src/env.spec.ts", "ledger_test.go", "test_ledger.py", "src/attest_ledger.py", "src/latest/env.ts"]
        `shouldBe` [True, True, True, True, True, True, True, False, False]
  describe "libraryName" $
    it "takes the name of a script that starts with a capital, such as Node.js, whatever the case of its ending, and not one in lower case, one in a folder or one with another ending" $
      map (matches libraryName) ["Node.js", "Vue.JS", "server.js", "Pages/Main.js", "Config.json"]
        `shouldBe` [True, True, False, False, False]
  describe "examplePath" $
    it "takes a file in a folder named example or examples at any depth, whatever its case, and not one where a folder or the file only holds the word in its name" $
      map (matches examplePath) ["examples/pay.ts", "crates/token/example/pay.rs", "Examples/live.ts", "src/counterexamples/pay.ts", "src/examples.ts"]
        `shouldBe` [True, True, True, False, False]
  describe "isReadme" $
    it "takes the README at the root under any case, and none in a folder or in another language" $
      map isReadme ["README.md", "Readme.rst", "readme", "docs/README.md", "README.zh-CN.md"]
        `shouldBe` [True, True, True, False, False]
  describe "pathChecks" $ do
    it "leaves a path unverified, not missing, while a delivered tree could not be read" $
      map checkStatus (pathChecks Map.empty ["src/main.rs"] [] [(delivered "acme/sdk", Just ["README.md"]), (delivered "acme/cli", Nothing)])
        `shouldBe` [Unverified]
    it "leaves a path unverified, not missing, while the cited version of a delivered repository could not be looked up" $
      map checkStatus (pathChecks Map.empty ["src/main.rs"] ["acme/cli"] [(delivered "acme/sdk", Just ["README.md"])])
        `shouldBe` [Unverified]
    it "leaves every path unverified where no delivered repository was identified, with the first eight names and how many more, and says nothing where the report names none" $ do
      map (\c -> (checkStatus c, checkSubject c, checkDetail c)) (pathChecks Map.empty ["a.rs", "b.rs", "c.rs", "d.rs", "e.rs", "f.rs", "g.rs", "h.rs", "i.rs", "version.txt"] [] [])
        `shouldBe` [(Unverified, "10 paths not known", "The delivery report names a.rs, b.rs, c.rs, d.rs, e.rs, f.rs, g.rs, h.rs and 2 more, and no delivered repository was identified, so nothing was looked up.")]
      map checkDetail (pathChecks Map.empty [] [] []) `shouldBe` []
    it "says of the only delivered repository, whose cited version could not be looked up, that the review did not read its code" $
      map checkDetail (pathChecks Map.empty ["src/main.rs"] ["acme/cli"] [])
        `shouldBe` ["The delivery report names src/main.rs; the review did not read the delivered code of acme/cli."]
    it "fails a path that no tree holds when every delivered tree was read" $
      map checkStatus (pathChecks Map.empty ["src/main.rs"] [] [(delivered "acme/sdk", Just ["README.md"])])
        `shouldBe` [Fail]
    it "still takes for missing a document that starts with a capital or lies in a folder, and a file that is no document" $
      map checkDetail (pathChecks Map.empty ["README.md", "CHANGELOG.md", "Änderungen.md", "docs/guide.md", "main.rs"] [] [(delivered "acme/sdk", Just ["README.md"])])
        `shouldBe` [ "README.md found in acme/sdk at 0123456789ab."
                   , "The delivery report names CHANGELOG.md, Änderungen.md, docs/guide.md and main.rs, which are not in acme/sdk at 0123456789ab."
                   ]
    it "lists a document named in lower case with no folder among the paths not known while a delivered tree could not be read" $
      map checkDetail (pathChecks Map.empty ["version.txt"] [] [(delivered "acme/sdk", Just ["README.md"]), (delivered "acme/cli", Nothing)])
        `shouldBe` ["The delivery report names version.txt, which is not in acme/sdk at 0123456789ab; the review did not read the delivered code of acme/cli."]
    it "counts a path that a tree holds also while another delivered tree could not be read" $
      map checkStatus (pathChecks Map.empty ["README.md", "src/main.rs"] [] [(delivered "acme/sdk", Just ["README.md"]), (delivered "acme/cli", Nothing)])
        `shouldBe` [Pass, Unverified]
    it "leaves nothing unverified when a tree holds every path, though another delivered tree could not be read" $
      map checkStatus (pathChecks Map.empty ["README.md"] [] [(delivered "acme/sdk", Just ["README.md"]), (delivered "acme/cli", Nothing)])
        `shouldBe` [Pass]
    it "names with a found path only the trees that hold one" $
      map checkDetail (pathChecks Map.empty ["proto/version.go"] [] [(delivered "acme/sdk", Just ["proto/version.go"]), (delivered "acme/cli", Just ["README.md"])])
        `shouldBe` ["proto/version.go found in acme/sdk at 0123456789ab."]
    it "links the delivered code that holds a found path, and the first that was read and lacks a missing one" $
      map checkUrl (pathChecks Map.empty ["proto/version.go", "main.rs"] [] [(delivered "acme/cli", Just ["README.md"]), (delivered "acme/sdk", Just ["proto/version.go"])])
        `shouldBe` map (Just . targetUrl . delivered) ["acme/sdk", "acme/cli"]
    it "names with the found paths each tree that holds any of them, and no other" $
      map checkDetail (pathChecks Map.empty ["proto/version.go", "src/main.rs"] [] [(delivered "acme/sdk", Just ["proto/version.go"]), (delivered "acme/cli", Just ["src/main.rs"]), (delivered "acme/docs", Just ["README.md"])])
        `shouldBe` ["proto/version.go and src/main.rs found in acme/sdk at 0123456789ab and acme/cli at 0123456789ab."]
    it "gives the missing paths a check with an id of its own, also when as many paths were found" $
      length (nubOrd (map findingId (pathChecks Map.empty ["README.md", "src/main.rs"] [] [(delivered "acme/sdk", Just ["README.md"])])))
        `shouldBe` 2
    it "leaves a file in a folder that a build or an install writes, and such a folder, unverified rather than missing" $
      map (\c -> (checkStatus c, checkSubject c, checkDetail c)) (pathChecks Map.empty ["dist/index.js", "node_modules/pkg/index.js", "apps/web/Out", "build.rs"] [] [(delivered "acme/sdk", Just ["README.md"])])
        `shouldBe` [ (Fail, "1 path missing", "The delivery report names build.rs, which is not in acme/sdk at 0123456789ab.")
                   , (Unverified, "3 paths not known", "The delivery report names dist/index.js, node_modules/pkg/index.js and apps/web/Out, which are not in acme/sdk at 0123456789ab; such a file may be one a build or an install writes.")
                   ]
    it "gives GitHub's list of files as the reason why a path, also one in a folder that a build writes, is not known only when the code of every repository was read" $ do
      let why others = map checkDetail (pathChecks Map.empty ["src/main.rs", "dist/index.js"] ["acme/sdk"] ((delivered "acme/sdk", Just ["README.md"]) : others))
      why [] `shouldBe` ["The delivery report names src/main.rs and dist/index.js, which are not in acme/sdk at 0123456789ab; GitHub's lists of the files of acme/sdk, at the delivered commit and at the report, could not all be read whole."]
      why [(delivered "acme/cli", Nothing)] `shouldBe` ["The delivery report names src/main.rs and dist/index.js, which are not in acme/sdk at 0123456789ab; the review did not read the delivered code of acme/cli."]
  describe "targetUrl" $
    it "is GitHub's page of the delivered commit, or of the repository where no commit was taken as delivered" $
      map (\sha -> targetUrl (delivered "acme/sdk"){targetSha = sha}) ["0123abc", ""]
        `shouldBe` ["https://github.com/acme/sdk/tree/0123abc", "https://github.com/acme/sdk"]
  describe "heldByNone" $
    it "holds for a name that no tree has, and for none while a tree could not be read or where no repository was identified" $ do
      let unheld unresolved trees = filter (heldByNone unresolved trees) ["scheme.md", "setup.md"]
      unheld [] [(delivered "acme/sdk", Just ["docs/scheme.md"]), (delivered "acme/web", Just ["README.md"])] `shouldBe` ["setup.md"]
      unheld [] [(delivered "acme/sdk", Just []), (delivered "acme/cli", Nothing)] `shouldBe` []
      unheld ["acme/cli"] [(delivered "acme/sdk", Just [])] `shouldBe` []
      unheld [] [] `shouldBe` []
  describe "mayBeServed" $
    it "takes a document named in lower case with no folder, also one ending in .markdown, .TXT or .rst" $
      filter mayBeServed ["setup.md", "version.txt", "guide.markdown", "notes.TXT", "guide.rst", "README.md", "Änderungen.md", "docs/guide.md", "main.rs"]
        `shouldBe` ["setup.md", "version.txt", "guide.markdown", "notes.TXT", "guide.rst"]
  describe "looseChecks" $
    it "names what no tree holds, and gives nothing without a name" $ do
      map (\c -> (checkStatus c, checkSubject c, checkDetail c)) (looseChecks Map.empty ["pkg/cli", "docs/fix"])
        `shouldBe` [(Unverified, "2 names not in the delivered code", "The delivery report names pkg/cli and docs/fix, which no delivered tree holds; such a name may be a branch's or a package's.")]
      looseChecks Map.empty [] `shouldBe` []
  describe "servedAt" $
    it "gives each document once at the root of each deployment, whatever its scheme and letter case, gives the first three with how many there are, and leaves out an address that cannot be read" $
      servedAt "Live at https://App.acme.io/démo and http://app.acme.io?x=1 and https://old.acme.io:port/ and https://pay.acme.io:8443#demo with the code at https://github.com/acme/app" ["version.txt", "über.md"]
        `shouldBe` (["https://app.acme.io/version.txt", "https://app.acme.io/%C3%BCber.md", "https://pay.acme.io:8443/version.txt"], 4)
  describe "servedAnswer" $
    it "gives the commit, short or full, and whether it is a delivered one, or says that none was found or that the document could not be read, as where a web page answers" $ do
      let targets = [delivered "acme/sdk", (delivered "acme/cli"){targetSha = "fedcba9876543210fedcba9876543210fedcba98"}]
          page = Response{responseStatus = 200, responseBody = "", responseCut = False, responseUrl = "", responseContentType = "text/plain"}
          answers =
            [ (Right page{responseBody = "build=20261203\nsha=0123456789abcdef0123456789abcdef01234567"}, Right "gives commit 0123456789ab, a delivered commit.")
            , (Right page{responseBody = "{\"commit\":\"fedcba9\"}", responseContentType = "application/json"}, Right "gives commit fedcba9, a delivered commit.")
            , (Right page{responseBody = "abcdef0"}, Right "gives commit abcdef0, not a delivered commit.")
            , (Right page{responseBody = "1.2.0 550e8400-e29b-41d4-a716-44665544000a 64f1c2ab34cd56ef78ab90cd"}, Right "is there, and the review found no commit in it.")
            , (Right page{responseStatus = 404}, Left "could not be read.")
            , (Right page{responseBody = "fedcba9", responseContentType = "Text/HTML"}, Left "could not be read.")
            , (Left "no answer", Left "could not be read.")
            ]
          named = ("app.acme.io/version.txt " <>)
      map (servedAnswer targets "https://app.acme.io/version.txt" . fst) answers `shouldBe` map (bimap named named . snd) answers
  describe "askedNote" $
    it "says how many addresses were asked where not all were, then of which day the answers are, and nothing where none was asked" $ do
      let note = askedNote (UTCTime (fromGregorian 2026 1 5) 0)
          ofDay = "The answers are of 2026-01-05, and a site may have been deployed again since the report."
      note ["a", "b", "c"] 4 `shouldBe` ["Only the first 3 of 4 addresses were asked.", ofDay]
      note ["a", "b", "c"] 3 `shouldBe` [ofDay]
      note [] 0 `shouldBe` []
  describe "servedChecks" $
    it "leaves the documents unverified, starts with the sentences it is given, says that no delivered tree holds them only when no address gave one, says where they may be when none was asked, and gives nothing without a document" $ do
      let checked = servedChecks Map.empty
          unread = Left "app.acme.io/version.txt could not be read."
          given = "beta.acme.io/version.txt gives commit abcdef0, not a delivered commit."
      map (\c -> (checkStatus c, checkSubject c, checkDetail c)) (checked ["version.txt"] [Left "The answers are of 2026-01-05.", unread])
        `shouldBe` [(Unverified, "1 document a deployment may serve", "The answers are of 2026-01-05. app.acme.io/version.txt could not be read. The delivery report names version.txt, which no delivered tree holds.")]
      map checkDetail (checked ["version.txt"] [unread, Right given]) `shouldBe` ["app.acme.io/version.txt could not be read. " <> given]
      map checkDetail (checked ["version.txt"] []) `shouldBe` ["The delivery report names version.txt, which no delivered tree holds; such a document may be one a deployment serves or a build writes."]
      checked [] [] `shouldBe` []
  describe "fileChecks" $ do
    it "counts a script named like a library, such as Node.js, only where a tree holds it" $
      (fst <$> said fileChecks sdk "It runs on `Node.js` and `Vue.JS`, and `App.js` is its page." (gitHub [] []))
        `shouldReturn` [(Pass, "App.js found in acme/sdk at 0123456789ab.")]
    it "looks for no path that labels a link to it, nor for one that the report links and names on another line too, and for one that labels a link to another place" $ do
      let linked = link "App.js" "blob/main/src/lib/App.js" <> ", " <> link "./src/lib/" "tree/main/src/lib" <> " and " <> link "src/" "blob/main/src/lib/App.js"
      mapM foundFor [linked, linked <> "\n\nThe page is `App.js` in `src/lib`, or `src/lib/App.js`.", link "src/lib" "tree/main" <> " and " <> link "App.js" "releases"]
        `shouldReturn` [[], [], ["src/lib and App.js found in acme/sdk at 0123456789ab."]]
    it "looks for the folder of a linked file, and for a file that the report links in a repository that is not delivered" $
      mapM foundFor [link "the page" "blob/main/src/lib/App.js" <> " is in `src/lib/`.", "[The page](https://github.com/acme/cli/blob/main/App.js) is `App.js`."]
        `shouldReturn` [["src/lib found in acme/sdk at 0123456789ab."], ["App.js found in acme/sdk at 0123456789ab."]]
    it "names a path that the report links only where it is missing, not where only the default branch held it or a list of files could not be read" $ do
      let guide = link "the guide" "blob/main/docs/usage.md" <> " is `docs/usage.md`."
          answers later = gitHub [laterSha] ((targetSha sdk, listOf []) : later)
      mapM (fmap fst . said fileChecks sdk guide . answers) [[(laterSha, listOf [])], [(laterSha, listOf ["docs/usage.md"])], []]
        `shouldReturn` [[(Fail, "The delivery report names docs/usage.md, which is not in acme/sdk at 0123456789ab.")], [], []]
    it "holds a folder with no slash at the end and a pattern to the delivered files, names them first, and leaves one that no file bears out unverified, not missing" $ do
      (checks, _) <- checkingCode fileChecks ["`pkg/crypto/key.go`, `pkg/crypto`, `pkg/*/key.go`, `pkg/cli`"] [(sdk, [("pkg/crypto/key.go", "")])] (gitHub [] [(targetSha sdk, listOf ["pkg/crypto/key.go"])])
      map outcome (filter ((== "MS-FILES") . checkRule) checks)
        `shouldBe` [ (Pass, "pkg/crypto, pkg/*/key.go and pkg/crypto/key.go found in acme/sdk at 0123456789ab.")
                   , (Unverified, "The delivery report names pkg/cli, which no delivered tree holds; such a name may be a branch's or a package's.")
                   ]
    it "marks the names and the documents that no delivered tree holds when the delivered commit is a guess" $ do
      let marksAt target = do
            (checks, _) <- checkingCode fileChecks ["See `src/cli` and `version.txt`."] [(target, [("src/App.js", "")])] (gitHub [laterSha] [(sha, listOf []) | sha <- [targetSha sdk, laterSha]])
            pure [checkAtGuess c | c <- checks, checkRule c == "MS-FILES"]
      mapM marksAt [sdk, sdk{targetGuessed = True}] `shouldReturn` [[False, False], [True, True]]
    it "asks GitHub for no list of files while an archive holds every named path, or while the code of a repository could not be read" $ do
      said fileChecks sdk "The page is `App.js`." (gitHub [] [])
        `shouldReturn` ([(Pass, "App.js found in acme/sdk at 0123456789ab.")], [])
      said (\input -> fileChecks input{inputUnresolved = ["acme/cli"]}) sdk "The guide is `docs/usage.md`." (gitHub [] [])
        `shouldReturn` ([(Unverified, "The delivery report names docs/usage.md, which is not in acme/sdk at 0123456789ab; the review did not read the delivered code of acme/cli.")], [])
    it "finds a path that the archive lacks, such as a submodule or a document that may be served, in GitHub's list of the commit's files" $
      said fileChecks sdk "`App.js` calls the code in `vendor/dep/`, as `notes.md` says." (gitHub [] [(targetSha sdk, listOf ["src/App.js", "vendor/dep", "notes.md"])])
        `shouldReturn` ([(Pass, "App.js, vendor/dep and notes.md found in acme/sdk at 0123456789ab.")], [listAt (targetSha sdk)])
    it "finds in GitHub's list of the commit's files also a submodule that the report names with no slash at the end" $
      said fileChecks sdk "The page calls the code in `src/dep`." (gitHub [] [(targetSha sdk, listOf ["src/App.js", "src/dep"])])
        `shouldReturn` ([(Pass, "src/dep found in acme/sdk at 0123456789ab.")], [listAt (targetSha sdk)])
    it "reads GitHub's list of the files of each delivered commit" $ do
      (checks, _) <- checkingCode fileChecks ["The guide is `docs/usage.md`."] [(target, [("src/App.js", "")]) | target <- [sdk, sdk{targetSha = laterSha}]] (gitHub [] [(targetSha sdk, listOf []), (laterSha, listOf ["docs/usage.md"])])
      [checkDetail c | c <- checks, checkRule c == "MS-FILES"] `shouldBe` ["docs/usage.md found in acme/sdk at fedcba987654."]
    it "looks for the license file in the archive alone, also when GitHub's list of the commit's files was read" $ do
      (checks, _) <- checkingCode fileChecks ["The code is in `vendor/dep/`."] [(sdk, [("LICENSE", "")])] (gitHub [] [(targetSha sdk, listOf ["vendor/dep"])])
      [checkStatus c | c <- checks, checkRule c == "MS-LICENSE"] `shouldBe` [Pass]
    it "leaves a path that only the default branch held at the report unverified, and fails those that no list has, also names close to a library's, such as Config.json" $ do
      let outcomes =
            [ (Pass, "App.js found in acme/sdk at 0123456789ab.")
            , (Fail, "The delivery report names server.js, Pages/Main.js and Config.json, which are not in acme/sdk at 0123456789ab.")
            , (Unverified, "The delivery report names docs/usage.md, which is not in acme/sdk at 0123456789ab, but was in a commit of the default branch dated by the time of the report.")
            ]
      said fileChecks sdk "See `App.js`, `docs/usage.md`, `server.js`, `Pages/Main.js` and `Config.json`." (gitHub [laterSha] [(targetSha sdk, listOf ["src/App.js"]), (laterSha, listOf ["src/App.js", "docs/usage.md"])])
        `shouldReturn` (outcomes, [listAt (targetSha sdk), "/repos/acme/sdk", pushes, listAt laterSha])
    it "gives the paths that only the default branch held at the report, also a document that may be served, one check with an id of its own, and marks as absent only those that no list has" $ do
      (checks, _) <- checkingCode fileChecks ["See `App.js`, `server.js`, `docs/usage.md` and `notes.md`."] [(sdk, [("src/App.js", "")])] (gitHub [laterSha] [(targetSha sdk, listOf ["src/App.js"]), (laterSha, listOf ["docs/usage.md", "notes.md"])])
      [(checkSubject c, checkCode c, checkDetail c) | c <- checks, checkRule c == "MS-FILES"]
        `shouldBe` [ ("1 path", Nothing, "App.js found in acme/sdk at 0123456789ab.")
                   , ("1 path missing", Just Absent, "The delivery report names server.js, which is not in acme/sdk at 0123456789ab.")
                   , ("2 paths only on the default branch", Nothing, "The delivery report names docs/usage.md and notes.md, which are not in acme/sdk at 0123456789ab, but were in a commit of the default branch dated by the time of the report.")
                   ]
    it "asks a linked deployment for a document that none of GitHub's lists has" $ do
      (found, asked) <- said fileChecks sdk "The app is live at https://93.184.216.34/ and gives its version in `version.txt`." (gitHub [laterSha] [(sha, listOf []) | sha <- [targetSha sdk, laterSha]])
      map (T.isInfixOf " since the report. 93.184.216.34/version.txt could not be read." . snd) found `shouldBe` [True]
      asked `shouldBe` [listAt (targetSha sdk), "/repos/acme/sdk", pushes, listAt laterSha, "/version.txt"]
    it "fails a path by GitHub's list of the delivered commit alone when that commit was the default branch's head at the report" $ do
      let missing = [(Fail, "The delivery report names docs/usage.md, which is not in acme/sdk at 0123456789ab.")]
          answers = gitHub [targetSha sdk] [(targetSha sdk, listOf ["src/App.js"])]
      said fileChecks sdk "The guide is `docs/usage.md`." answers `shouldReturn` (missing, [listAt (targetSha sdk), "/repos/acme/sdk", pushes])
    it "leaves a path that only the default branch held at the report unverified also when the delivered commit is a guess, such as the head of a branch that the report links" $
      (fst <$> said fileChecks sdk{targetGuessed = True} "The guide is `docs/usage.md`." (gitHub [laterSha] [(targetSha sdk, listOf []), (laterSha, listOf ["docs/usage.md"])]))
        `shouldReturn` [(Unverified, "The delivery report names docs/usage.md, which is not in acme/sdk at 0123456789ab, but was in a commit of the default branch dated by the time of the report.")]
    it "leaves a path, also a document that may be served, unverified while GitHub cuts short its list of the delivered commit or of the default branch's head, or while that head is not known" $ do
      let whole = (targetSha sdk, listOf [])
          cutShort = object ["truncated" .= True, "tree" .= ([] :: [Value])]
          unread = [gitHub [] [(targetSha sdk, cutShort)], gitHub [laterSha] [whole, (laterSha, cutShort)], gitHub [] [whole]]
      mapM (fmap fst . said fileChecks sdk "See `docs/usage.md` and `notes.md`.") unread
        `shouldReturn` replicate 3 [(Unverified, "The delivery report names docs/usage.md and notes.md, which are not in acme/sdk at 0123456789ab; GitHub's lists of the files of acme/sdk, at the delivered commit and at the report, could not all be read whole.")]
  where
    -- what the check of the named paths says of a report that delivers src/lib/App.js
    foundFor report = do
      (checks, _) <- checkingCode fileChecks [report] [(sdk, [("src/lib/App.js", "")])] (gitHub [] [])
      pure [checkDetail c | c <- checks, checkRule c == "MS-FILES"]
    delivered repo =
      Target
        { targetRepo = repo
        , targetSha = "0123456789abcdef0123456789abcdef01234567"
        , targetHow = "tag v1.0.0 named in the delivery report"
        , targetGuessed = False
        , targetBeforeReport = True
        , targetAlsoNamed = []
        }

-- | What the check of the named paths says of a report with these words that
-- delivers this commit, whose archive holds src/App.js, and what GitHub and
-- the web are asked for besides the check runs.
said :: (CheckInput -> IO [Check]) -> Target -> Text -> Answers -> IO ([(Status, Text)], [Text])
said checks target report answers = do
  (found, asked) <- checkingCode checks [report] [(target, [("src/App.js", "")])] answers
  pure ([outcome c | c <- found, checkRule c == "MS-FILES"], filter (not . T.isInfixOf "/check-runs?") asked)

-- | A link to a place in acme/sdk that a code span labels.
link :: Text -> Text -> Text
link label place = "[`" <> label <> "`](https://github.com/acme/sdk/" <> place <> ")"

-- | GitHub's answers about acme/sdk: the commits that a push before the
-- report left as the head of its default branch, and the files of commits.
gitHub :: [Text] -> [(Text, Value)] -> Answers
gitHub heads lists call = case callPath call of
  "/repos/acme/sdk" -> (200, object ["default_branch" .= String "main"])
  path
    | path == pushes -> (200, toJSON [object ["after" .= sha, "timestamp" .= String "2026-01-04T00:00:00Z"] | sha <- heads])
    | otherwise -> maybe (404, Null) (200,) (lookup path [(listAt sha, list) | (sha, list) <- lists])

-- | GitHub's list of the files of a commit.
listOf :: [Text] -> Value
listOf paths = object ["truncated" .= False, "tree" .= [object ["path" .= path] | path <- paths]]

-- | Where GitHub gives the files of a commit of acme/sdk.
listAt :: Text -> Text
listAt sha = "/repos/acme/sdk/git/trees/" <> sha <> "?recursive=1"

-- | Where GitHub gives the pushes to the default branch of acme/sdk.
pushes :: Text
pushes = "/repos/acme/sdk/activity?ref=refs%2Fheads%2Fmain&per_page=100"

-- | A commit that acme/sdk's default branch got after the delivered one.
laterSha :: Text
laterSha = "fedcba9876543210"
