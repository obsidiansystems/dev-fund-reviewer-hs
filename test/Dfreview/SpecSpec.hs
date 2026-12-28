-- | Reading a milestone from the proposal its issue names, on a stand-in for
-- GitHub.
module Dfreview.SpecSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..))
import Data.Time.Calendar (fromGregorian)
import Dfreview.GitHub (getIssue)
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
specOf merged = do
  (gh, _) <- answering (fund merged)
  Right issue <- getIssue gh "canton-foundation/canton-dev-fund" 7
  loadSpec gh Nothing issue

spec :: Spec
spec = describe "loadSpec" $ do
  it "takes the champion and the organization of a merged proposal, and neither of one that nobody has approved" $ do
    let named merged = (\found -> (M.specChampionLines found, M.specOrganization found)) <$> specOf merged
    named True `shouldReturn` (["@reviewer-one"], Just "Acme")
    named False `shouldReturn` ([], Nothing)

  it "names the criteria that the proposal sets for the whole grant, at its last milestone" $ do
    found <- specOf True
    M.proposalGrant <$> M.specProposal found `shouldBe` Just ["A1"]
