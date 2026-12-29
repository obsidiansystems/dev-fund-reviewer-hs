-- | The builds of the DARs that Daml packages take from others.
module Dfreview.Sandbox.Plan.DamlNeededSpec (spec, buildOf) where

import Data.List (permutations)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.DamlNeeded (DarBuild (..), neededBuilds)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Plan.DamlNeeded" $
  describe "neededBuilds" $ do
    let dar package = package <> "/.daml/dist/x-current.dar"
        build package taken = DarBuild{buildDar = dar package, buildIn = package, buildTakes = map dar taken}
        command package = buildOf (T.pack package) "x-current.dar"

    it "builds each DAR in its package's folder, under the name asked for and after those that the package takes, in whatever order they are given" $ do
      neededBuilds [] `shouldBe` []
      neededBuilds [build "lib/b" ["lib/held"]] `shouldBe` [command "lib/b"]
      map neededBuilds (permutations [build "lib/a" ["lib/b", "lib/c"], build "lib/b" ["lib/c"], build "lib/c" []])
        `shouldBe` replicate 6 (map command ["lib/c", "lib/b", "lib/a"])

    it "builds two DARs of one package, and once each of two packages that take each other's" $ do
      neededBuilds [(build "lib/a" []){buildDar = "lib/a/.daml/dist/" <> name} | name <- ["a-1.dar", "a-2.dar"]]
        `shouldMatchList` map (buildOf "lib/a") ["a-1.dar", "a-2.dar"]
      neededBuilds [build "lib/a" ["lib/b"], build "lib/b" ["lib/a"]] `shouldMatchList` map command ["lib/a", "lib/b"]

-- | The command that builds a DAR, by its file name, in the folder of its
-- package.
buildOf :: Text -> Text -> Text
buildOf package dar =
  "{ [ -e '" <> path <> "' ] || (cd '" <> package <> "' && dpm build -o '.daml/dist/" <> dar <> "') || echo '[dfreview] " <> path <> " was not built, and the run goes on'; }"
  where
    path = package <> "/.daml/dist/" <> dar
