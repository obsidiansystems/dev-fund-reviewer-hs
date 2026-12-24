-- | Who wrote the commits of a proposal PR, as GitHub lists them, and who
-- of an issue's authors the conflict rule makes grantees.
module Dfreview.GranteesSpec (spec) where

import Data.Aeson (Value (..), eitherDecode, object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Dfreview.GitHub (Issue (..))
import Dfreview.Grantees (CommitAuthor (..), grantOrganizations, granteeSet, resolveGrantees)
import Dfreview.StandIn (Answers, Call (..), answering)
import Dfreview.Types.Milestone (SpecSource (..))
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.People (FundLists (..), Grant (..), ListsSource (..), People (..), Person (..), Role (..), noTagging)
import Dfreview.Types.State (emptyState)
import Test.Hspec

-- | Two listed reviewers: one from Acme and Beta Labs, one from another
-- organization.
lists :: FundLists
lists =
  FundLists
    { listsPeople = People (Map.fromList [reviewer "acme-reviewer" ["Beta Labs", "Acme"], reviewer "other-reviewer" ["Other Labs"]])
    , listsTagging = noTagging
    , listsGrants = []
    , listsSource = ListsFund
    }
  where
    reviewer login orgs = (login, Person{personLogin = login, personName = Nothing, personRoles = [Sig], personOrgs = orgs, personTeam = Nothing})

-- | A milestone of a proposal whose Organization field names Acme Labs.
milestone :: M.Spec
milestone =
  M.Spec
    { M.specSource = FromProposal
    , M.specMilestone = Just "2"
    , M.specCriteria = []
    , M.specNotJudged = []
    , M.specProposal = Nothing
    , M.specChampionLines = []
    , M.specOrganization = Just "Acme Labs"
    , M.specNotes = []
    }

-- | The proposal of a pull request that is not merged.
openProposal :: M.Proposal
openProposal =
  M.Proposal
    { M.proposalPr = 12
    , M.proposalPath = "proposals/acme.md"
    , M.proposalCommit = "abc123"
    , M.proposalText = ""
    , M.proposalAuthor = "alice-dev"
    , M.proposalMergedAt = Nothing
    , M.proposalSection = Nothing
    , M.proposalParts = []
    , M.proposalOutside = Nothing
    }

-- | The milestone's issue, opened by this login.
issueBy :: Text -> Issue
issueBy author =
  Issue
    { issueNumber = 7
    , issueTitle = "Milestone 2"
    , issueBody = ""
    , issueOpen = True
    , issueAuthor = author
    , issueLabels = []
    , issueAssignees = []
    , issueIsPull = False
    , issueCreatedAt = at
    , issueUpdatedAt = at
    , issueClosedAt = Nothing
    , issueUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/7"
    }
  where
    at = UTCTime (fromGregorian 2026 10 28) 0

-- | GitHub's list of the commits of PR 12: a hundred by grantee-one on the
-- first page, and one by grantee-two on the second.
commitPages :: Answers
commitPages call = case T.stripPrefix "/repos/canton-foundation/canton-dev-fund/pulls/12/commits?per_page=100&page=" (callPath call) of
  Just "1" -> (200, toJSON (replicate 100 (commitBy "grantee-one")))
  Just "2" -> (200, toJSON [commitBy "grantee-two"])
  _ -> (404, Null)
  where
    commitBy login = object ["author" .= object ["login" .= (login :: Text), "type" .= ("User" :: Text)]]

spec :: Spec
spec = do
  describe "CommitAuthor" $ do
    it "reads who wrote each commit of a pull request, leaving out bots and commits whose e-mail address matches no account" $
      fmap (mapMaybe commitAuthorLogin) (eitherDecode commits) `shouldBe` Right ["alice-dev", "bob-dev"]

    it "reads the person who wrote a commit, not the account that committed it" $
      fmap (mapMaybe commitAuthorLogin) (eitherDecode webEdit) `shouldBe` Right ["alice-dev"]

  describe "granteeSet" $
    it "makes a listed reviewer a grantee when the proposal names one of their organizations, and no other reviewer" $ do
      let grantees author = granteeSet (emptyState 7) lists (grantOrganizations milestone lists) Nothing (issueBy author) []
      grantees "acme-reviewer" `shouldBe` ["acme-reviewer"]
      grantees "other-reviewer" `shouldBe` []

  describe "grantOrganizations" $
    it "reads those grantees.yml lists for the PR of a proposal that names none, also before the PR is merged" $ do
      let entry pr = Grant{grantPr = pr, grantLogins = [], grantOrgs = ["Acme"]}
          organizations pr = grantOrganizations milestone{M.specProposal = Just openProposal, M.specOrganization = Nothing} lists{listsGrants = [entry pr]}
      map organizations [12, 13] `shouldBe` [["Acme"], []]

  describe "resolveGrantees" $
    it "makes the authors of a merged proposal's commits grantees, those on the second page of commits too, and nobody for a proposal not merged" $ do
      (gh, _) <- answering commitPages
      let grantees mergedAt = resolveGrantees gh lists (emptyState 7) milestone{M.specProposal = Just openProposal{M.proposalMergedAt = mergedAt}} (issueBy "grantee-one") []
      grantees (Just (UTCTime (fromGregorian 2026 9 1) 0)) `shouldReturn` ["alice-dev", "grantee-one", "grantee-two"]
      grantees Nothing `shouldReturn` []
  where
    -- A page of GitHub's list of a pull request's commits, each commit cut to
    -- its sha and the account GitHub links to its author.
    commits =
      "[{\"sha\": \"d02f00f100d2edd4c5a5c43564233baa17c3485d\", \"author\": {\"login\": \"alice-dev\", \"type\": \"User\"}},\
      \ {\"sha\": \"f32af56b1cc66cbf5c64c91eaa8d6a1a194e4874\", \"author\": {\"login\": \"bob-dev\", \"type\": \"User\"}},\
      \ {\"sha\": \"b83e8fc18ca85d904cc366b163fcc379fe7395f6\", \"author\": {\"login\": \"github-actions[bot]\", \"type\": \"Bot\"}},\
      \ {\"sha\": \"781d1f124e38162e4c0f857ecce7d3bd83a8b5a9\", \"author\": null}]"
    -- An edit made on GitHub's website, which GitHub's own account commits.
    webEdit =
      "[{\"sha\": \"8f78793ea2762c8caa7945262b63ff63e5c5cc91\", \"author\": {\"login\": \"alice-dev\", \"type\": \"User\"}, \"committer\": {\"login\": \"web-flow\", \"type\": \"User\"}}]"
