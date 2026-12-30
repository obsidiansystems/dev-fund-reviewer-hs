-- | Reading a milestone from the proposal its issue names, on a stand-in for
-- GitHub.
module Dfreview.SpecSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Dfreview.GitHub (Issue (..), getIssue)
import Dfreview.Spec (loadSpec)
import Dfreview.StandIn (Answers, Call (..), answering, issueAnswers, proposalPull)
import Dfreview.Types.Milestone qualified as M
import Test.Hspec

-- | The Fund's repository with milestone issue 7, which names pull request 12
-- for its proposal. The pull request is merged or still open.
fund :: Bool -> Answers
fund merged call = case callPath call of
  "/repos/canton-foundation/canton-dev-fund/pulls/12" -> (200, pull)
  "/repos/canton-foundation/canton-dev-fund/pulls/12/files?per_page=100&page=1" ->
    (200, toJSON [object ["filename" .= String "proposals/acme.md", "status" .= String "added"]])
  path
    | "/repos/canton-foundation/canton-dev-fund/commits?" `T.isPrefixOf` path -> (200, toJSON [object ["sha" .= String "b0b0"]])
    | "/proposals/acme.md" `T.isSuffixOf` path -> (200, String proposal)
    | otherwise -> issueAnswers day 7 ("Proposal: " <> address) [] call
  where
    day = UTCTime (fromGregorian 2026 10 28) 0
    address = "https://github.com/canton-foundation/canton-dev-fund/pull/12" :: Text
    proposal =
      T.unlines
        [ "**Organisation:** Acme\n**Champion:** @reviewer-one\n"
        , "### Milestone 1: Alpha\n- **Deliverables:** A wallet for every user.\n"
        , "### Milestone 2: Beta\n- **Deliverables:** A command line client.\n"
        , "## Acceptance Criteria\n\n- All code is published under Apache 2.0."
        ]
    pull = proposalPull 12 (concat [["state" .= String "closed", "merged_at" .= day, "merge_commit_sha" .= String "b0b0"] | merged])

-- | What the bot reads of that milestone.
specOf :: Bool -> IO M.Spec
specOf merged = specFrom (fund merged) id

-- | The same from these answers of GitHub, with the issue changed.
specFrom :: Answers -> (Issue -> Issue) -> IO M.Spec
specFrom answers change = do
  (gh, _) <- answering answers
  Right issue <- getIssue gh "canton-foundation/canton-dev-fund" 7
  loadSpec gh Nothing (change issue)

spec :: Spec
spec = describe "loadSpec" $ do
  it "takes the champion and the organization of a merged proposal, and neither of one that nobody has approved" $ do
    let named merged = (\found -> (M.specChampionLines found, M.specOrganization found)) <$> specOf merged
    named True `shouldReturn` (["@reviewer-one"], Just "Acme")
    named False `shouldReturn` ([], Nothing)

  it "keeps a merged proposal that has no section for the milestone, or whose milestone the title does not name" $ do
    let named title merged = (\found -> (M.specSource found, M.proposalPr <$> M.specProposal found, M.specChampionLines found, M.specOrganization found)) <$> specFrom (fund merged) (\issue -> issue{issueTitle = title})
        noSection = M.FromIssue "PR #12 has no section for Milestone 3"
        noNumber = M.FromIssue "the issue title names no single milestone"
    traverse (`named` True) ["Milestone 3: Gamma", "Monthly report"]
      `shouldReturn` [(why, Just 12, ["@reviewer-one"], Just "Acme") | why <- [noSection, noNumber]]
    traverse (`named` False) ["Milestone 3: Gamma", "Monthly report"]
      `shouldReturn` [(why, Nothing, [], Nothing) | why <- [noSection, noNumber]]

  it "keeps no proposal of a merged pull request that holds none or two, since nothing says which is the grant's" $ do
    let holding names call
          | "/files?per_page=100&page=1" `T.isSuffixOf` callPath call =
              (200, toJSON [object ["filename" .= String name, "status" .= String "added"] | name <- names])
          | otherwise = fund True call
        keptOf names = M.specProposal <$> specFrom (holding names) (\issue -> issue{issueTitle = "Monthly report"})
    traverse keptOf [[], ["proposals/acme.md", "rfps/proposals/acme.md"]] `shouldReturn` [Nothing, Nothing]

  it "says why it reads the issue when that names no pull request, or one that is not there" $ do
    let sourceFor body = M.specSource <$> specFrom (fund True) (\issue -> issue{issueBody = body})
    traverse sourceFor ["Our milestone.", "Proposal: https://github.com/canton-foundation/canton-dev-fund/pull/13"]
      `shouldReturn` [M.FromIssue "the issue names no proposal PR", M.FromIssue "PR #13 was not found"]

  it "names the criteria that the proposal sets for the whole grant, at its last milestone" $ do
    found <- specOf True
    M.proposalGrant <$> M.specProposal found `shouldBe` Just ["A1"]
