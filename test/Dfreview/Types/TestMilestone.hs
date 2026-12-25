-- | A milestone and its proposal, for the examples of what the bot reads of
-- the proposal's pull request.
module Dfreview.Types.TestMilestone (milestone, openProposal) where

import Dfreview.Types.Milestone (SpecSource (..))
import Dfreview.Types.Milestone qualified as M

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
    , M.proposalGrant = []
    }
