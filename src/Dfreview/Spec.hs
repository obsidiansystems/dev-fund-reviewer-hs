-- | Reading a milestone's criteria from the approved proposal the issue names, or
-- from the issue body when the issue names no proposal or no section of one is
-- tied to it. The pure parts are in @Dfreview.Spec.*@; this module ties them to
-- the few GitHub reads that the proposal needs.
module Dfreview.Spec
  ( loadSpec
  , proposalCriteria
  , issueCriteria
  ) where

import Data.List (nub)
import Data.Maybe (fromMaybe, isJust, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.GitHub (GitHub, Issue (..))
import Dfreview.Spec.Criteria (numberDrafts, sectionDrafts)
import Dfreview.Spec.Proposal (Loaded (..), ReadResult (..), readProposal)
import Dfreview.Spec.Proposal.File (fieldValue)
import Dfreview.Spec.Reference (milestoneNumber, proposalPrs)
import Dfreview.Spec.Scope (Scoped (..), scope)
import Dfreview.Spec.Sections
  ( Section (..)
  , SectionStyle (..)
  , findSection
  , milestoneSections
  )
import Dfreview.Text (linesOf)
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
loadSpec :: GitHub -> Maybe UTCTime -> Issue -> IO Spec
loadSpec gh cutoff issue = do
  let title = issueTitle issue
      body = issueBody issue
      number = milestoneNumber title
      prs = proposalPrs title body
  if null prs
    then pure (fromIssue "the issue names no proposal PR" number body [])
    else case number of
      Nothing -> pure (fromIssue "the issue title names no single milestone" Nothing body [])
      Just n -> do
        (tied, reasons) <- tryPrs gh cutoff n prs
        case tied of
          Just (pr, loaded, found, notes) -> pure (fromProposal pr loaded found notes (Just n))
          Nothing -> pure (fromIssue (noSectionReason n reasons) number body [])

-- | Try each PR in order; an approved text wins over the head of a PR that is not
-- merged, so a tie on the head is kept until a merged PR ties or the list ends.
tryPrs
  :: GitHub
  -> Maybe UTCTime
  -> Text
  -> [Int]
  -> IO (Maybe (Int, Loaded, Section, [Text]), [(Int, Text, [Text])])
tryPrs gh cutoff n prs = go [] Nothing prs
  where
    go reasons open [] = pure (open, reverse reasons)
    go reasons open (pr : rest) = do
      result <- readProposal gh cutoff pr
      case result of
        ReadNone why notes -> go ((pr, why, notes) : reasons) open rest
        ReadFiles loads notes -> case firstSection n loads of
          Nothing ->
            go
              ((pr, "PR #" <> showText pr <> " has no section for Milestone " <> n, notes) : reasons)
              open
              rest
          Just (loaded, found)
            | isMerged (loadedProposal loaded) -> pure (Just (pr, loaded, found, notes), reverse reasons)
            | otherwise ->
                go
                  ((pr, "PR #" <> showText pr <> " is not merged", notes) : reasons)
                  (Just (pr, loaded, found, notes))
                  rest

    firstSection number loads =
      listToMaybe
        [ (loaded, found)
        | loaded <- loads
        , Just found <- [findSection number (milestoneSections (proposalText (loadedProposal loaded)))]
        ]

isMerged :: Proposal -> Bool
isMerged proposal = isJust (proposalMergedAt proposal)

fromProposal :: Int -> Loaded -> Section -> [Text] -> Maybe Text -> Spec
fromProposal pr loaded found notes number =
  Spec
    { specSource = FromProposal
    , specMilestone = number
    , specCriteria = criteria
    , specNotJudged = scopedNotJudged scoped
    , specProposal = Just proposal
    , specChampionLine = champion
    , specOrganization = organization
    , specNotes = sourceNote <> countNote <> notJudgedNote <> droppedNote <> notes
    }
  where
    proposal0 = loadedProposal loaded
    text = proposalText proposal0
    proposal = proposal0{proposalSection = Just (sectionStart found, sectionEnd found)}
    numberText = fromMaybe "" number
    (criteria, scoped) = proposalCriteria text found numberText
    merged = isMerged proposal0
    champion = if merged then fieldValue "Champion" text else Nothing
    organization = if merged then fieldValue "Organization" text else Nothing

    path = T.pack (proposalPath proposal0)
    commit = proposalCommit proposal0
    how
      | merged = "the merged text of PR #" <> showText pr
      | otherwise = "the head of PR #" <> showText pr <> ", which nobody has approved"
    sourceNote =
      ["The criteria are read from " <> path <> " at " <> commit <> " (" <> how <> "), " <> linesText found <> "."]

    deliverables = length [c | c <- criteria, criterionKind c == Deliverable]
    acceptances = length [c | c <- criteria, criterionKind c == Acceptance]
    countNote =
      [ "The section and the proposal's acceptance criteria give "
          <> showText deliverables
          <> " "
          <> pluralWord deliverables "deliverable" "deliverables"
          <> " and "
          <> showText acceptances
          <> " "
          <> pluralWord acceptances "acceptance criterion" "acceptance criteria"
          <> "."
      ]

    notJudgedNote
      | null (scopedNotJudged scoped) = []
      | otherwise =
          [ "Of the proposal's acceptance criteria, "
              <> showText (length (scopedNotJudged scoped))
              <> " "
              <> (if length (scopedNotJudged scoped) == 1 then "is" else "are")
              <> " set for another milestone or for the whole grant, so "
              <> (if length (scopedNotJudged scoped) == 1 then "it is" else "they are")
              <> " not judged at this milestone."
          ]

    droppedNote
      | scopedDropped scoped == 0 = []
      | otherwise =
          [ showText (scopedDropped scoped)
              <> " "
              <> (if scopedDropped scoped == 1 then "sentence" else "sentences")
              <> " of the proposal's acceptance criteria "
              <> (if scopedDropped scoped == 1 then "says" else "say")
              <> " how the Fund decides and "
              <> (if scopedDropped scoped == 1 then "is" else "are")
              <> " not criteria."
          ]

-- | Criteria read from an issue body, when the issue names no proposal PR or no
-- PR's proposal holds the milestone's section.
fromIssue :: Text -> Maybe Text -> Text -> [Text] -> Spec
fromIssue reason number body notes =
  Spec
    { specSource = FromIssue reason
    , specMilestone = number
    , specCriteria = criteria
    , specNotJudged = []
    , specProposal = Nothing
    , specChampionLine = Nothing
    , specOrganization = Nothing
    , specNotes =
        ["The criteria are read from the issue body, because " <> reason <> "."]
          <> notes
          <> countNote
          <> missingNote
    }
  where
    criteria = issueCriteria number body
    deliverables = length [c | c <- criteria, criterionKind c == Deliverable]
    acceptances = length [c | c <- criteria, criterionKind c == Acceptance]
    countNote
      | null criteria = []
      | otherwise =
          [ "The issue body gives "
              <> showText deliverables
              <> " "
              <> pluralWord deliverables "deliverable" "deliverables"
              <> " and "
              <> showText acceptances
              <> " "
              <> pluralWord acceptances "acceptance criterion" "acceptance criteria"
              <> "."
          ]
    missingNote
      | null criteria =
          ["The issue body holds no criteria for " <> milestoneLabel number <> "."]
      | otherwise = []

-- | The criteria a proposal's text gives one milestone: those of the
-- milestone's own section, then those of the proposal-wide acceptance
-- section that are judged at this milestone. Also what became of the rest
-- of that section.
proposalCriteria :: Text -> Section -> Text -> ([Criterion], Scoped)
proposalCriteria text found number = (numberDrafts (sectionDrafts text found <> scopedJudged scoped), scoped)
  where
    scoped = scope text (milestoneSections text) number

-- | The criteria an issue body gives a milestone: those of the body's
-- section for it, or of the whole body when the body has no milestone
-- sections at all.
issueCriteria :: Maybe Text -> Text -> [Criterion]
issueCriteria number body = numberDrafts drafts
  where
    sections = milestoneSections body
    drafts = case number >>= \n -> findSection n sections of
      Just section -> sectionDrafts body section
      Nothing
        | null sections -> sectionDrafts body (wholeBody body)
        | otherwise -> []

wholeBody :: Text -> Section
wholeBody body =
  Section
    { sectionNumber = ""
    , sectionTitle = ""
    , sectionStart = 0
    , sectionEnd = length (linesOf body)
    , sectionStyle = HeadingSection
    , sectionCells = []
    , sectionReplacement = False
    }

-- | The first PR in order whose proposal file holds the milestone's section.
noSectionReason :: Text -> [(Int, Text, [Text])] -> Text
noSectionReason n reasons =
  case nub [why | (_, why, _) <- reasons] of
    [] -> "no PR the issue names holds Milestone " <> n
    why : more -> T.intercalate "; " (why : more)

milestoneLabel :: Maybe Text -> Text
milestoneLabel Nothing = "this milestone"
milestoneLabel (Just n) = "Milestone " <> n

linesText :: Section -> Text
linesText section
  | sectionStart section == sectionEnd section = "line " <> showText (sectionStart section)
  | otherwise =
      "lines " <> showText (sectionStart section) <> "-" <> showText (sectionEnd section)

pluralWord :: Int -> Text -> Text -> Text
pluralWord n one many = if n == 1 then one else many

showText :: Show a => a -> Text
showText = T.pack . show
