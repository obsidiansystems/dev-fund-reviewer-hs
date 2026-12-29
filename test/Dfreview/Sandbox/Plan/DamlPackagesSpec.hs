-- | What the review reads of the Daml packages of small repositories: their
-- folders, the packages that build the DARs of others, and the DARs that come
-- from elsewhere.
module Dfreview.Sandbox.Plan.DamlPackagesSpec (spec) where

import Data.Set qualified as Set
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.DamlNeeded (DarBuild (..))
import Dfreview.Sandbox.Plan.DamlPackages
import Dfreview.Sandbox.PlanSpec (filesWith, needing, remoteDar, takes)
import Dfreview.Sandbox.Project (ProjectFiles (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Plan.DamlPackages" $ do
  describe "packageFiles" $
    it "gives the daml.yaml of each package that a multi-package.yaml lists, and none of a list that leaves the repository" $
      packageFiles (filesWith [("daml/multi-package.yaml", "packages:\n  - ./main\n"), ("pool/multi-package.yaml", "packages:\n  - ../elsewhere\n")]) `shouldBe` ["daml/main/daml.yaml"]

  describe "damlPackages" $
    it "refuses a Daml package folder outside the repository" $ do
      damlPackages "packages: [./a, ./b]\n" `shouldBe` Just ["./a", "./b"]
      damlPackages "packages:\n  - ../elsewhere\n" `shouldBe` Nothing

  describe "packageFolders" $
    it "takes at most ten Daml packages of folders, and every one that a Daml project in the root lists, but none that is built for its DAR alone" $ do
      let taken root = length (packageFolders (filesWith [(path, "") | path <- root <> [name : "/daml.yaml" | name <- ['a' .. 'k']]]))
      map taken [[], ["multi-package.yaml"]] `shouldBe` [10, 11]
      packageFolders (needing ["vendor/a"] [("app/daml.yaml", ""), ("vendor/a/daml.yaml", "")]) `shouldBe` ["app"]

  describe "packagesRead" $
    it "gives the folder of each daml.yaml that was read, one that is built for its DAR alone too, and of no other file" $
      packagesRead (needing ["vendor/a"] [("app/daml.yaml", ""), ("daml.yaml", ""), ("lib/multi-package.yaml", ""), ("vendor/a/daml.yaml", "")]) `shouldBe` ["app", ".", "vendor/a"]

  describe "onlyPackages" $
    it "keeps the files of these packages and, step by step, of those that build a DAR which one of them takes, and no others" $ do
      let app = ("app/daml.yaml", takes ["../lib/.daml/dist/lib.dar"])
          lib = ("lib/daml.yaml", takes ["../model/.daml/dist/model.dar"])
          model = ("model/daml.yaml", "")
          files = filesWith [app, lib, model, ("daml/multi-package.yaml", ""), ("other/daml.yaml", takes ["../app/.daml/dist/app.dar"])]
      map (`onlyPackages` files) [["app"], ["model"]] `shouldBe` [filesWith [app, lib, model], filesWith [model]]

  describe "neededPackages" $ do
    let dar package name = "../vendor/" <> package <> "/.daml/dist/" <> name
        app dars = ("app/daml.yaml", takes dars)
        -- these files, read of a repository with these paths
        reading files paths = (filesWith files){projectPaths = Just (Set.fromList paths)}

    it "names each package once that builds a DAR which a package takes, as the DARs come, also one that stands with the id of its main package, and none when no DAR is taken" $ do
      let next dars = neededPackages (reading [app dars] ["vendor/a/daml.yaml", "vendor/b/daml.yaml"])
      next [dar "b" "b.dar", dar "a" "a-1.dar", dar "a" "a-2.dar"] `shouldBe` ["vendor/b", "vendor/a"]
      neededPackages (reading [("app/daml.yaml", "data-dependencies:\n  - value: " <> dar "a" "a.dar" <> "\n    main-package-id: 1f3a\n")] ["vendor/a/daml.yaml"]) `shouldBe` ["vendor/a"]
      next [] `shouldBe` []

    it "names none for a DAR that the repository holds, that no package of it builds or whose path is not safe on a command line, nor when GitHub did not list the paths" $ do
      neededPackages (reading [app [dar "a" "a.dar"]] ["vendor/a/daml.yaml", "vendor/a/.daml/dist/a.dar"]) `shouldBe` []
      neededPackages (reading [app [dar "b" "b.dar", dar "a" "my a.dar"]] ["vendor/a/daml.yaml"]) `shouldBe` []
      neededPackages (filesWith [app [dar "a" "a.dar"]]) `shouldBe` []

    it "names a package past the ten that the review builds by itself when one of them takes its DAR, and none that only such a package takes" $ do
      let ten = [(name : "/daml.yaml", "") | name <- ['a' .. 'j']]
      neededPackages (reading (("k/daml.yaml", takes [dar "a" "a.dar"]) : ten) ["vendor/a/daml.yaml"]) `shouldBe` []
      neededPackages (reading (("a/daml.yaml", takes ["../k/.daml/dist/k.dar"]) : ("k/daml.yaml", "") : drop 1 ten) ["k/daml.yaml"]) `shouldBe` ["k"]

    it "names no package that the review builds by itself or that was named before, and at most twenty with those named before" $ do
      let names = [[name] | name <- ['a' .. 'u']]
          many = reading [app [dar (T.pack name) "x.dar" | name <- names]] ["vendor/" <> name <> "/daml.yaml" | name <- names]
      length (neededPackages many) `shouldBe` 20
      neededPackages many{projectNeeded = map ("vendor/" <>) (take 19 names)} `shouldBe` ["vendor/t"]
      neededPackages (needing [] [app [dar "a" "a.dar"], ("vendor/a/daml.yaml", "")]) `shouldBe` []

  describe "darBuilds" $
    it "gives each DAR once that these packages, or one that is built for its DAR alone, take from a package, with the DARs that this package takes" $ do
      let app = ("app/daml.yaml", takes ["../lib/.daml/dist/lib.dar", "../held.dar"])
          needed = ("vendor/a/daml.yaml", takes ["../../lib/.daml/dist/lib.dar", "../../model/.daml/dist/model.dar"])
          files = needing ["vendor/a"] [app, needed, ("lib/daml.yaml", takes ["../held.dar"]), ("model/daml.yaml", ""), ("held.dar", "")]
      [(buildDar build, buildIn build, buildTakes build) | build <- darBuilds files ["app"]]
        `shouldBe` [("lib/.daml/dist/lib.dar", "lib", ["held.dar"]), ("model/.daml/dist/model.dar", "model", [])]

  describe "fetchWords" $
    it "says that the project may fetch a DAR and what follows from that, and nothing of one that a package's build makes" $
      map fetchWords ["deps/token.dar", "../k/.daml/dist/k-1.0.0.dar"]
        `shouldBe` ["; the project may fetch it in a step that the review does not run, so the review neither built nor tested the code that needs it", ""]

  describe "remoteWords" $
    it "says that the review has no copy of a DAR from elsewhere, and what follows from that" $
      remoteWords `shouldBe` ", which comes from outside the delivered repository and was not downloaded, so the review neither built nor tested the code that needs it"

  describe "remoteDars" $ do
    it "gives each DAR that these packages take from another git repository or from a registry, with the folder of its package, and no file of the delivered repository" $ do
      let asset = "git:github.com/example/registry?asset=registry-0.1.0.dar&release=registry-0.1.0"
          registry = "oci://ghcr.io/example/token@sha256:9f86d081884c7d659a2feaa0c55ad015a3bf4f1b2b0b822cd15d6c15b0f00a08"
          files = filesWith [("app/daml.yaml", "dependencies:\n  - daml-prim\n  - " <> remoteDar <> "\n" <> takes [asset, "../git/token.dar"]), ("lib/daml.yaml", takes [registry]), ("other/daml.yaml", takes [remoteDar])]
      remoteDars files ["app", "lib"] `shouldBe` [("app", remoteDar), ("app", asset), ("lib", registry)]

    it "gives one whose address stands in parts below git by its url and the asset of a release, one with the id of its main package by its value, and none for a dependency in another form" $ do
      let taken item = remoteDars (filesWith [("app/daml.yaml", "data-dependencies:\n  - " <> item)]) ["app"]
      taken "git:\n      url: github.com/example/tokens\n      ref: v2\n      path: dars/token.dar\n" `shouldBe` [("app", "git:github.com/example/tokens")]
      taken "git:\n      url: github.com/example/tokens\n      release: v2\n      asset: token.dar\n" `shouldBe` [("app", "git:github.com/example/tokens?asset=token.dar")]
      taken ("value: " <> remoteDar <> "\n    main-package-id: 1f3a\n") `shouldBe` [("app", remoteDar)]
      concatMap taken ["git:\n      ref: v2\n", "path: dars/token.dar\n", "3.5\n"] `shouldBe` []

  describe "resolve" $
    it "takes back each step up that stays in the repository, and keeps one that leaves it" $
      map resolve ["./app/../lib/", "a/../../token.dar"] `shouldBe` ["lib", "../token.dar"]
