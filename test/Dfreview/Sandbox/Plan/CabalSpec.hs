-- | The plan for a Haskell project that Cabal builds: the settings that Cabal
-- gets, what phase 1 downloads, what is built of it before phase 2, and what
-- phase 2 runs.
module Dfreview.Sandbox.Plan.CabalSpec (spec) where

import Dfreview.Sandbox.Plan.Cabal
import Dfreview.Sandbox.Plan.Common (LangPlan (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Plan.Cabal" $ do
  describe "cabalPlan" $ do
    it "writes settings without optimisation and with as many jobs as the container has processors, and downloads the packages of the build and the tests in two calls" $
      langFetch cabalPlan
        `shouldBe` [ "printf '%s\\n' 'repository hackage.haskell.org' '  url: https://hackage.haskell.org/' '  secure: True' '' 'remote-repo-cache: /w/home/.cabal/packages' 'optimization: False' 'documentation: False' > /w/cabal.config"
                   , "echo \"jobs: $DFR_CPUS\" >> /w/cabal.config"
                   , "cabal update"
                   , "cabal build all --enable-tests --only-download"
                   , "cabal build all --enable-tests --only-download"
                   ]

    it "builds the packages that the project needs in a step of their own" $
      langPackages cabalPlan `shouldBe` ["cabal build all --enable-tests --keep-going --only-dependencies"]

    it "builds all packages and then runs all their tests, whatever the build did, with the settings and the packages of phase 1" $ do
      langEnv cabalPlan `shouldBe` [("CABAL_CONFIG", "/w/cabal.config"), ("CABAL_DIR", "/w/home/.cabal")]
      langTest cabalPlan
        `shouldBe` ["{ cabal build all --enable-tests --keep-going; echo '[dfreview] build exited' $?; } && cabal test all --enable-tests --test-show-details=direct --keep-going -j1"]

  describe "targetsCommand" $
    it "builds the targets with all jobs, and runs their tests with one when the build succeeded" $
      targetsCommand "'ledger' 'api:spec'"
        `shouldBe` "cabal build 'ledger' 'api:spec' --enable-tests --keep-going && cabal test 'ledger' 'api:spec' --enable-tests --test-show-details=direct --keep-going -j1"
