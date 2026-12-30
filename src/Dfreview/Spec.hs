-- | Reading a milestone's criteria from the approved proposal the issue names, or
-- from the issue body when the issue names no proposal or no section of one is
-- tied to it. The pure parts are in @Dfreview.Spec.*@; this module ties them to
-- the few GitHub reads that the proposal needs.
module Dfreview.Spec
  ( loadSpec
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (partition)
import Data.Maybe (isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.GitHub (GitHub, Issue (..))
import Dfreview.Spec.Find (Found (..), sectionOf)
import Dfreview.Spec.Find qualified as Find
import Dfreview.Spec.Milestone (Reading (..), bodyReading, milestoneReading, readingCriteria)
import Dfreview.Spec.Notes (NotJudged (..), linesText)
import Dfreview.Spec.Page (Page, pageOf)
import Dfreview.Spec.Proposal (Loaded (..), ReadResult (..), readProposal)
import Dfreview.Spec.Proposal.File (championLines, organizationLine)
import Dfreview.Spec.Reference (proposalPrs)
import Dfreview.Spec.Sections (Layout, Section (..), layoutOf)
import Dfreview.Spec.Title (MilestoneRef (..), milestoneOf)
import Dfreview.Text (showText)
import Dfreview.Types.Milestone
  ( Criterion (..)
  , CriterionKind (..)
  , Proposal (..)
  , Spec (..)
  , SpecSource (..)
  )

-- | The milestone's criteria, read from the approved proposal the issue names, or
-- else from the issue body. With a cutoff, a merged proposal is read as it was
-- then. A failed read is thrown; a PR that does not hold the section is a reason.
-- When no section is tied, the approved proposal of the first PR is kept all the same,
-- since it says who the grantee, the champion and the organization are.
loadSpec :: GitHub -> Maybe UTCTime -> Issue -> IO Spec
loadSpec gh cutoff Issue{issueTitle = title, issueBody = body} =
  case (proposalPrs title body, number) of
    ([], _) -> pure (fromIssue "the issue names no proposal PR" number Nothing body)
    (pr : _, Nothing) -> do
      result <- readProposal gh cutoff pr
      pure (fromIssue "the issue title names no single milestone" Nothing (approved result) body)
    (prs, Just n) -> do
      (tied, untied) <- tryPrs gh cutoff ref n prs
      pure $ case tied of
        Just (pr, tie, notes) -> fromProposal pr tie notes (Just n)
        Nothing -> fromIssue (noSectionReason n (map untiedWhy untied)) number (untiedProposal =<< listToMaybe untied) body
  where
    ref@MilestoneRef{refNumber = number} = milestoneOf title

-- | The proposal that a PR holds, if the PR is merged and so approved. Where it
-- holds several, nothing says which is the grant's, and none is given.
approved :: ReadResult -> Maybe Proposal
approved = \case
  ReadFiles [Loaded{loadedProposal = proposal}] _ | isMerged proposal -> Just proposal
  _ -> Nothing

-- | A proposal file with the section it holds for the milestone.
data Tie = Tie
  { tieLoaded :: Loaded
  , tiePage :: Page
  , tieLayout :: Layout
  , tieFound :: Found
  }

-- | A PR that did not give the milestone's section.
data Untied = Untied
  { untiedWhy :: Text
  , untiedProposal :: Maybe Proposal
  -- ^ The approved proposal that it holds all the same.
  }

-- | Try each PR in order; an approved text wins over the head of a PR that is not
-- merged, so a tie on the head is kept until a merged PR ties or the list ends.
tryPrs
  :: GitHub
  -> Maybe UTCTime
  -> MilestoneRef
  -> Text
  -> [Int]
  -> IO (Maybe (Int, Tie, [Text]), [Untied])
tryPrs gh cutoff ref n = go [] Nothing
  where
    go untied open [] = pure (open, reverse untied)
    go untied open (pr : rest) = do
      result <- readProposal gh cutoff pr
      let without why = Untied{untiedWhy = why, untiedProposal = approved result} : untied
          name = "PR #" <> showText pr
      case result of
        ReadNone why _ -> go (without why) open rest
        ReadFiles loads notes -> do
          let allFound = found loads
          case (tiesOf allFound, guessed allFound) of
            (tie : _, _)
              | isMerged (loadedProposal (tieLoaded tie)) -> pure (Just (pr, tie, notes), reverse untied)
              | otherwise -> go (without (name <> " is not merged")) (Just (pr, tie, notes)) rest
            ([], True) -> go (without (name <> " names Milestone " <> n <> onlyShared)) open rest
            ([], False) -> go (without (name <> " has no section for Milestone " <> n)) open rest

    onlyShared = " only in headings that name several milestones, and the number alone does not say which is meant"

    found loads =
      [ (loaded, page, layout, sectionOf page layout ref)
      | loaded <- loads
      , let page = pageOf (proposalText (loadedProposal loaded))
      , let layout = layoutOf page
      ]
    tiesOf allFound =
      [ Tie{tieLoaded = loaded, tiePage = page, tieLayout = layout, tieFound = section}
      | (loaded, page, layout, Find.Tied section) <- allFound
      ]
    guessed = any isGuess
      where
        isGuess (_, _, _, Find.Guess _) = True
        isGuess _ = False

isMerged :: Proposal -> Bool
isMerged = isJust . proposalMergedAt

fromProposal :: Int -> Tie -> [Text] -> Maybe Text -> Spec
fromProposal pr tie notes number =
  Spec
    { specSource = FromProposal
    , specMilestone = number
    , specCriteria = criteria
    , specNotJudged = map notJudgedText (readingNotJudged reading)
    , specProposal = Just proposal
    , specChampionLines = champion
    , specOrganization = organization
    , specNotes = sourceNote <> countNote criteria "The section and the proposal's acceptance criteria give " <> readingNotes reading <> notes
    }
  where
    proposal0 = loadedProposal (tieLoaded tie)
    text = proposalText proposal0
    section = foundSection (tieFound tie)
    sectionSpan = (sectionStart section, sectionEnd section)
    proposal =
      proposal0
        { proposalSection = Just sectionSpan
        , proposalParts = readingParts reading
        , proposalOutside = readingOutside reading
        , proposalGrant = map criterionId (readingGrant reading)
        }
    reading = milestoneReading (tiePage tie) (tieLayout tie) (tieFound tie)
    criteria = readingCriteria reading
    merged = isMerged proposal0
    champion = if merged then championLines text else []
    organization = if merged then organizationLine text else Nothing

    path = T.pack (proposalPath proposal0)
    commit = proposalCommit proposal0
    how
      | merged = "the merged text of PR #" <> showText pr
      | otherwise = "the head of PR #" <> showText pr <> ", which nobody has approved"
    sourceNote =
      [ "The criteria are read from "
          <> path
          <> " at "
          <> commit
          <> " ("
          <> how
          <> "), "
          <> linesText [sectionSpan]
          <> "."
      ]

-- | Criteria read from an issue body, when the issue names no proposal PR or no
-- PR's proposal holds the milestone's section. The approved proposal is given
-- where there is one.
fromIssue :: Text -> Maybe Text -> Maybe Proposal -> Text -> Spec
fromIssue reason number proposal body =
  Spec
    { specSource = FromIssue reason
    , specMilestone = number
    , specCriteria = criteria
    , specNotJudged = []
    , specProposal = proposal
    , specChampionLines = maybe [] (championLines . proposalText) proposal
    , specOrganization = organizationLine . proposalText =<< proposal
    , specNotes =
        ["The criteria are read from the issue body, because " <> reason <> "."]
          <> countNote criteria "The issue body gives "
          <> readingNotes reading
          <> missingNote
    }
  where
    reading = bodyReading (pageOf body)
    criteria = readingCriteria reading
    missingNote
      | null criteria && null (readingNotes reading) =
          ["The issue body holds no criteria for " <> maybe "this milestone" ("Milestone " <>) number <> "."]
      | otherwise = []

-- | How many deliverables and acceptance criteria were read; nothing when none was.
countNote :: [Criterion] -> Text -> [Text]
countNote criteria start
  | null criteria = []
  | otherwise =
      [ start
          <> showText deliverables
          <> " "
          <> (if deliverables == 1 then "deliverable" else "deliverables")
          <> " and "
          <> showText acceptances
          <> " "
          <> (if acceptances == 1 then "acceptance criterion" else "acceptance criteria")
          <> "."
      ]
  where
    -- Wrong if CriterionKind gains a third constructor.
    (ds, as) = partition ((== Deliverable) . criterionKind) criteria
    deliverables = length ds
    acceptances = length as

-- | Why no PR that the issue names gave the milestone's section.
noSectionReason :: Text -> [Text] -> Text
noSectionReason n whys = case nubOrd whys of
  [] -> "no PR the issue names holds Milestone " <> n
  reasons -> T.intercalate "; " reasons
