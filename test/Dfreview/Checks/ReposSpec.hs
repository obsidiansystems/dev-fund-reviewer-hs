-- | What a consumer notices of 'Dfreview.Checks.Repos': the repositories a
-- report delivers, and the cap the review reads.
module Dfreview.Checks.ReposSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Repos (capRepos, deliveredRepos, isCodeLink, upstreamOwners)
import Dfreview.Config.Limits (ReadLimits (..))
import Test.Hspec (Spec, describe, it, shouldBe)

limits :: ReadLimits
limits = ReadLimits{readLinksPerReport = 80, readReposPerReport = 3, readBodyBytes = 16000000}

sample :: Text
sample =
  T.unlines
    [ "The code is at https://github.com/acme/sdk/tree/v1.2.0 and the docs at"
    , "https://github.com/acme/docs. The ledger is upstream:"
    , "https://github.com/canton-network/ledger. The release is"
    , "https://github.com/acme/sdk/releases/tag/v1.2.0."
    ]

spec :: Spec
spec = do
  describe "isCodeLink" $ do
    it "takes a repository page, a file, a commit and a release" $ do
      isCodeLink "https://github.com/acme/sdk" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk/tree/v1.2.0" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk/commit/abc0123456789" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk/releases/tag/v1.2.0" `shouldBe` True
    it "takes a repository page with a closing slash, a query or a fragment, and any spelling of the host" $ do
      isCodeLink "https://github.com/acme/sdk/" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk?tab=readme-ov-file" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk#readme" `shouldBe` True
      isCodeLink "https://www.github.com/acme/sdk" `shouldBe` True
      isCodeLink "https://GitHub.com/acme/sdk" `shouldBe` True
    it "refuses an issue, a pull request and an account" $ do
      isCodeLink "https://github.com/acme/sdk/issues/7" `shouldBe` False
      isCodeLink "https://github.com/acme/sdk/pull/9" `shouldBe` False
      isCodeLink "https://github.com/acme" `shouldBe` False

  describe "deliveredRepos" $ do
    let noProposal = ""
        noIssue = ""

    it "keeps the repositories of the report's own links, in order of first appearance" $ do
      deliveredRepos upstreamOwners noProposal noIssue (linksOf sample) ["acme"] `shouldBe` ["acme/sdk", "acme/docs"]

    it "names the repository of a page link without its query or fragment" $ do
      let links' = ["https://github.com/acme/sdk?tab=readme-ov-file", "https://GitHub.com/acme/docs/#readme"]
      deliveredRepos upstreamOwners noProposal noIssue links' ["acme"] `shouldBe` ["acme/sdk", "acme/docs"]

    it "keeps a repository of an upstream organization that the proposal also links" $ do
      let proposal = "Built on https://github.com/canton-network/ledger."
      deliveredRepos upstreamOwners proposal noIssue (linksOf sample) ["acme"] `shouldBe` ["acme/sdk", "acme/docs", "canton-network/ledger"]

    it "keeps a repository of an upstream organization whose owner is a grantee" $
      deliveredRepos upstreamOwners noProposal noIssue (linksOf sample) ["acme", "canton-network"]
        `shouldBe` ["acme/sdk", "acme/docs", "canton-network/ledger"]

    it "keeps a repository of an upstream organization when it is the only one linked" $ do
      let links' = ["https://github.com/daml/language"]
      deliveredRepos upstreamOwners noProposal noIssue links' [] `shouldBe` ["daml/language"]

    it "leaves out a repository of an upstream organization nobody else links" $
      deliveredRepos upstreamOwners noProposal noIssue (linksOf sample) ["nobody"] `shouldBe` ["acme/sdk", "acme/docs"]

    it "does not take a repository as delivered because the report links one of its issues" $ do
      let links' = ["https://github.com/acme/sdk/tree/v1.0.0", "https://github.com/other/tool/issues/7", "https://github.com/other/tool/pull/9"]
      deliveredRepos upstreamOwners noProposal noIssue links' [] `shouldBe` ["acme/sdk"]

    it "never takes the Fund's own repository as delivered" $ do
      let links' = ["https://github.com/acme/sdk", "https://github.com/canton-foundation/canton-dev-fund/blob/main/proposals/acme.md"]
          proposal = "Tracked in https://github.com/canton-foundation/canton-dev-fund."
      deliveredRepos upstreamOwners proposal noIssue links' [] `shouldBe` ["acme/sdk"]

  describe "capRepos" $
    it "keeps at most the limit, first linked first" $
      capRepos limits ["a/one", "b/two", "c/three", "d/four"] `shouldBe` ["a/one", "b/two", "c/three"]
  where
    linksOf text = filter isWebLink (T.words (T.replace "(" " " (T.replace ")" " " text)))
    isWebLink = T.isPrefixOf "https://"
