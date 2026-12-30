-- | What a consumer notices of 'Dfreview.Checks.Repos': the repositories a
-- report delivers, and the cap the review reads.
module Dfreview.Checks.ReposSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Repos (capRepos, deliveredRepos, isCodeLink, isUpstream, upstreamOwners)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.TestMilestone (milestone, openProposal)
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

-- | What the bot reads of a proposal with this text that names no organization.
proposing :: Text -> M.Spec
proposing text = milestone{M.specProposal = Just openProposal{M.proposalText = text}, M.specOrganization = Nothing}

-- | An issue with this title and an empty body.
titled :: Text -> M.IssueRef
titled title =
  M.IssueRef
    { M.issueRefNumber = 12
    , M.issueRefTitle = title
    , M.issueRefUrl = "https://example.test/issues/12"
    , M.issueRefState = M.Open
    , M.issueRefBody = ""
    }

spec :: Spec
spec = do
  describe "isCodeLink" $ do
    it "takes a repository page, a file, a commit and a release" $ do
      isCodeLink "https://github.com/acme/sdk" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk/tree/v1.2.0" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk/commit/abc0123456789" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk/releases/tag/v1.2.0" `shouldBe` True
    it "takes a repository page with a closing slash, a query or a fragment, and any spelling of the scheme and the host" $ do
      isCodeLink "https://github.com/acme/sdk/" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk?tab=readme-ov-file" `shouldBe` True
      isCodeLink "https://github.com/acme/sdk#readme" `shouldBe` True
      isCodeLink "https://www.github.com/acme/sdk" `shouldBe` True
      isCodeLink "https://GitHub.com/acme/sdk" `shouldBe` True
      isCodeLink "HTTP://github.com/acme/sdk" `shouldBe` True
      isCodeLink "github.com/acme/sdk" `shouldBe` True
    it "refuses an issue, a pull request, an account, a name with an escape and another host" $ do
      isCodeLink "https://github.com/acme/sdk/issues/7" `shouldBe` False
      isCodeLink "https://github.com/acme/sdk/pull/9" `shouldBe` False
      isCodeLink "https://github.com/acme" `shouldBe` False
      isCodeLink "https://github.com/acme/" `shouldBe` False
      isCodeLink "https://github.com/acme/my%20sdk" `shouldBe` False
      isCodeLink "https://gitlab.com/acme/sdk" `shouldBe` False

  describe "isUpstream" $
    it "goes by the owner of the repository, without case" $
      filter (isUpstream upstreamOwners) ["Canton-Network/ledger", "acme/canton-network"] `shouldBe` ["Canton-Network/ledger"]

  describe "deliveredRepos" $ do
    let noProposal = proposing ""
        noIssue = titled "Milestone 1"
        fromPages title repos =
          deliveredRepos upstreamOwners noProposal (titled title) (map ("https://github.com/" <>) repos) []
        upstreamGrant = noProposal{M.specOrganization = Just "Digital Asset"}
        upstreamLinks =
          [ "https://github.com/digital-asset/gateway/commit/0123456789abcdef"
          , "https://github.com/canton-network/ledger/blob/main/README.md"
          ]

    it "keeps the repositories of the report's own links, in order of first appearance" $ do
      deliveredRepos upstreamOwners noProposal noIssue (linksOf sample) ["acme"] `shouldBe` ["acme/sdk", "acme/docs"]

    it "names the repository of a page link without its query or fragment, and of a clone address without its .git" $ do
      let links' = ["https://github.com/acme/sdk?tab=readme-ov-file", "https://GitHub.com/acme/docs/#readme", "https://github.com/acme/cli.git"]
      deliveredRepos upstreamOwners noProposal noIssue links' ["acme"] `shouldBe` ["acme/sdk", "acme/docs", "acme/cli"]

    it "keeps a repository of an upstream organization that the proposal also links" $ do
      let proposal = proposing "Built on https://github.com/canton-network/ledger."
      deliveredRepos upstreamOwners proposal noIssue (linksOf sample) ["acme"] `shouldBe` ["acme/sdk", "acme/docs", "canton-network/ledger"]

    it "keeps a repository of an upstream organization whose owner is a grantee" $
      deliveredRepos upstreamOwners noProposal noIssue (linksOf sample) ["acme", "canton-network"]
        `shouldBe` ["acme/sdk", "acme/docs", "canton-network/ledger"]

    it "keeps a repository of an upstream organization when it is the only one linked" $ do
      let links' = ["https://github.com/daml/language"]
      deliveredRepos upstreamOwners noProposal noIssue links' [] `shouldBe` ["daml/language"]

    it "leaves out a repository of an upstream organization nobody else links" $
      deliveredRepos upstreamOwners noProposal noIssue ["https://github.com/acme/sdk", "https://github.com/canton-network/ledger"] ["acme"] `shouldBe` ["acme/sdk"]

    it "keeps the upstream repositories whose files the report links or that it pins, when the grant's organization is an upstream one" $
      deliveredRepos upstreamOwners upstreamGrant noIssue upstreamLinks [] `shouldBe` ["digital-asset/gateway", "canton-network/ledger"]

    it "leaves out an upstream repository linked by its page or a pull request alone, beside those whose files the report links or that it pins" $ do
      let links' = upstreamLinks <> ["https://github.com/canton-network/docs", "https://github.com/canton-network/console/pull/9"]
      deliveredRepos upstreamOwners upstreamGrant noIssue links' [] `shouldBe` ["digital-asset/gateway", "canton-network/ledger"]

    it "leaves out the upstream repositories whose files the report links or that it pins, for another organization's grant, for one that names no organization, and beside a repository outside them" $ do
      deliveredRepos upstreamOwners noProposal{M.specOrganization = Just "Acme Labs"} noIssue upstreamLinks [] `shouldBe` []
      deliveredRepos upstreamOwners noProposal noIssue upstreamLinks [] `shouldBe` []
      deliveredRepos upstreamOwners upstreamGrant noIssue (upstreamLinks <> ["https://github.com/aggregator/adapters"]) [] `shouldBe` []

    it "keeps a repository whose owner the proposal also links or names in a code span" $ do
      let proposal = proposing "The SDK goes in `acme/sdk`, built on the package `@other/kit`; the tools stay at https://github.com/beta/tools."
          links' = ["https://github.com/acme/docs", "https://github.com/beta/cli/tree/main", "https://github.com/other/toolkit"]
      deliveredRepos upstreamOwners proposal noIssue links' [] `shouldBe` ["acme/docs", "beta/cli"]

    it "keeps a repository that the grant's organization owns, beside other parties' code, also when the report links only its page or its site on GitHub Pages" $ do
      let ofGrant link = deliveredRepos upstreamOwners noProposal{M.specOrganization = Just "Acme Labs, Inc."} noIssue ["https://github.com/aggregator/adapters", link] []
      ofGrant "https://github.com/acme-labs/analyzer" `shouldBe` ["acme-labs/analyzer"]
      ofGrant "https://acmelabs.github.io/analyzer/start" `shouldBe` ["acmelabs/analyzer"]
      ofGrant "https://github.com/labs/analyzer" `shouldBe` []

    it "reads the proposal's addresses in angle brackets, in bold and in code spans too" $ do
      let proposal = proposing "The SDK is <https://github.com/acme/sdk>, the tools **https://github.com/beta/tools**, the library `https://github.com/gamma/lib`."
          links' = ["https://github.com/acme/docs", "https://github.com/beta/cli", "https://github.com/gamma/site", "https://github.com/other/toolkit"]
      deliveredRepos upstreamOwners proposal noIssue links' [] `shouldBe` ["acme/docs", "beta/cli", "gamma/site"]

    it "keeps a repository the report pins to a release or one of its files, a tag or a commit" $ do
      let links' =
            [ "https://github.com/acme/sdk/releases/tag/v1.0.0"
            , "https://github.com/beta/cli/tree/v2.1.0"
            , "https://github.com/sigma/kit/tree/v1.2"
            , "https://github.com/gamma/lib/commit/0123456789abcdef"
            , "https://github.com/reviewer/sdk/tree/review/fixes"
            , "https://github.com/delta/dars/releases/download/v1.0.0/delta.dar"
            , "http://www.github.com/omega/app/blob/0123456789abcdef/src/Main.hs"
            ]
      deliveredRepos upstreamOwners noProposal noIssue links' [] `shouldBe` ["acme/sdk", "beta/cli", "sigma/kit", "gamma/lib", "delta/dars", "omega/app"]

    it "reads a repository's name without case, and gives it as it was first linked" $
      deliveredRepos upstreamOwners noProposal noIssue ["https://github.com/Acme/SDK", "https://github.com/acme/sdk/releases/tag/v1.0.0"] []
        `shouldBe` ["Acme/SDK"]

    it "keeps a repository when the report links files of it and no other repository outside the upstream organizations" $ do
      let links' = ["https://github.com/team/contracts", "https://github.com/team/contracts/blob/dev/DESIGN.md"]
      deliveredRepos upstreamOwners noProposal noIssue links' ["acme"] `shouldBe` ["team/contracts"]
      deliveredRepos upstreamOwners noProposal noIssue (links' <> ["https://github.com/aggregator/adapters"]) ["acme"] `shouldBe` []
      deliveredRepos upstreamOwners noProposal noIssue (links' <> ["https://github.com/canton-network/ledger"]) ["acme"] `shouldBe` ["team/contracts"]

    it "counts a folder and a file's raw and blame views among a repository's files" $
      map (\view -> deliveredRepos upstreamOwners noProposal noIssue ["https://github.com/team/contracts/" <> view <> "/dev/src"] []) ["tree", "raw", "blame"]
        `shouldBe` replicate 3 ["team/contracts"]

    it "leaves out a repository whose code the report links once, by lines of a file, also at a commit or as the only one linked" $ do
      let quoting links' = deliveredRepos upstreamOwners noProposal noIssue links' ["acme"]
          atCommit = "https://github.com/other/app/blob/0123456789abcdef/src/Main.hs#L10-L20"
      quoting ["https://github.com/acme/sdk", atCommit] `shouldBe` ["acme/sdk"]
      quoting ["https://github.com/other/app/blob/main/src/Main.hs#L7"] `shouldBe` []
      quoting ["https://github.com/canton-network/ledger/blob/main/README.md?plain=1#L7"] `shouldBe` []
      quoting [atCommit, atCommit, "https://github.com/other/app/pull/9"] `shouldBe` []

    it "keeps the only repository outside the upstream organizations whose files the report links, beside one that it quotes" $ do
      let links' = ["https://github.com/team/contracts/blob/dev/DESIGN.md", "https://github.com/other/app/blob/0123456789abcdef/src/Main.hs#L10-L20"]
      deliveredRepos upstreamOwners noProposal noIssue links' ["acme"] `shouldBe` ["team/contracts"]

    it "keeps a repository when the report links lines of its code and more of it" $ do
      let andLines link = deliveredRepos upstreamOwners noProposal noIssue ["https://github.com/team/contracts/blob/dev/Main.daml#L7", link] []
      andLines "https://github.com/team/contracts" `shouldBe` ["team/contracts"]
      andLines "https://github.com/team/contracts/blob/dev/Main.daml#L10-L20" `shouldBe` ["team/contracts"]

    it "keeps a repository that the report only quotes, when the proposal or the issue names it, or a grantee or the grant's organization owns it" $ do
      let quoting proposal issue = deliveredRepos upstreamOwners proposal issue ["https://github.com/other/demo-app/blob/0123456789abcdef/src/Main.hs#L10-L20"]
      quoting (proposing "It extends other/demo-app.") noIssue [] `shouldBe` ["other/demo-app"]
      quoting noProposal noIssue{M.issueRefBody = "It extends other/demo-app."} [] `shouldBe` ["other/demo-app"]
      quoting noProposal (titled "Demo App #18 Milestone 1: The CLI") [] `shouldBe` ["other/demo-app"]
      quoting noProposal noIssue ["other"] `shouldBe` ["other/demo-app"]
      quoting noProposal{M.specOrganization = Just "Other GmbH"} noIssue [] `shouldBe` ["other/demo-app"]

    it "keeps the quoted repositories of the grant's own organization, not those of the other upstream ones" $ do
      let quotes = ["https://github.com/digital-asset/gateway/blob/main/README.md#L7", "https://github.com/canton-network/ledger/blob/main/README.md#L7"]
      deliveredRepos upstreamOwners upstreamGrant noIssue quotes [] `shouldBe` ["digital-asset/gateway"]

    it "leaves out a repository nothing ties to the grant, when the report links only its page" $
      deliveredRepos upstreamOwners noProposal noIssue ["https://github.com/aggregator/adapters"] ["acme"] `shouldBe` []

    it "keeps the only repository outside the upstream organizations, linked by its page alone, when the issue's title names it" $ do
      let devkit = fromPages "Acme DevKit #18 Milestone 1: The CLI"
      devkit ["acme-labs/acme-devkit"] `shouldBe` ["acme-labs/acme-devkit"]
      devkit ["canton-network/ledger", "acme-labs/acme_devkit"] `shouldBe` ["acme-labs/acme_devkit"]
      devkit ["acme-labs/acme-devkit", "aggregator/adapters"] `shouldBe` []

    it "leaves out a repository linked by its page alone when the title holds only a part of its name, or its name is one word" $ do
      fromPages "Acme DevKit #18 Milestone 1: The CLI" ["acme-labs/acme-devkit-cli"] `shouldBe` []
      fromPages "Acme Wallet #18 Milestone 1: The CLI" ["acme-labs/wallet"] `shouldBe` []

    it "leaves out a repository linked by its page alone when only the proposal's words name it" $ do
      let proposal = proposing "The token is not listed in the Aggregator Adapters yet."
      deliveredRepos upstreamOwners proposal noIssue ["https://github.com/aggregator/aggregator-adapters"] [] `shouldBe` []

    it "takes the repository behind a site on GitHub Pages, when no linked one is the delivery and its owner or the title ties it to the grant" $ do
      let site = ["https://acme.github.io/acme-devkit/start", "https://Acme.github.io/acme-devkit#cli"]
          devkit = titled "Acme DevKit #18 Milestone 1: The CLI"
      deliveredRepos upstreamOwners noProposal noIssue site ["acme"] `shouldBe` ["acme/acme-devkit"]
      deliveredRepos upstreamOwners noProposal devkit ("https://github.com/aggregator/adapters" : site) [] `shouldBe` ["acme/acme-devkit"]
      deliveredRepos upstreamOwners noProposal devkit ("https://github.com/acme/sdk/tree/v1.0.0" : site) [] `shouldBe` ["acme/sdk"]
      deliveredRepos upstreamOwners noProposal noIssue site [] `shouldBe` []

    it "takes no repository from the site of an account or of an upstream organization" $ do
      let proposal = proposing "Built on https://github.com/digital-asset/daml."
      deliveredRepos upstreamOwners noProposal noIssue ["https://acme.github.io", "https://acme.github.io/"] ["acme"] `shouldBe` []
      deliveredRepos upstreamOwners proposal noIssue ["https://digital-asset.github.io/daml/start"] [] `shouldBe` []

    it "does not take a repository as delivered because the report links one of its issues" $ do
      let links' = ["https://github.com/acme/sdk/tree/v1.0.0", "https://github.com/other/tool/issues/7", "https://github.com/other/tool/pull/9"]
      deliveredRepos upstreamOwners noProposal noIssue links' [] `shouldBe` ["acme/sdk"]

    it "never takes the Fund's own repository as delivered, whatever the case of its name" $ do
      let links' = ["https://github.com/acme/sdk", "https://github.com/canton-foundation/canton-dev-fund/blob/main/proposals/acme.md"]
          proposal = proposing "Tracked in https://github.com/canton-foundation/canton-dev-fund."
      deliveredRepos upstreamOwners proposal noIssue links' ["acme"] `shouldBe` ["acme/sdk"]
      deliveredRepos upstreamOwners proposal noIssue ["https://github.com/acme/sdk", "https://github.com/Canton-Foundation/Canton-Dev-Fund"] ["acme"]
        `shouldBe` ["acme/sdk"]

  describe "capRepos" $ do
    it "takes at most the limit, first linked first, and gives the others apart" $
      capRepos limits ["a/one", "b/two", "c/three", "d/four", "e/five"] `shouldBe` (["a/one", "b/two", "c/three"], ["d/four", "e/five"])

    it "counts a repository given twice once" $
      capRepos limits ["a/one", "a/one", "b/two", "c/three"] `shouldBe` (["a/one", "b/two", "c/three"], [])
  where
    linksOf text = filter isWebLink (T.words (T.replace "(" " " (T.replace ")" " " text)))
    isWebLink = T.isPrefixOf "https://"
