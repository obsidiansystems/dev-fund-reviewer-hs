-- | Which issues the bot reviews: a milestone issue of a grant, not a pull
-- request, not the proposal tracker, not a scope amendment or an uplift
-- vote. One rule for the trigger, the review and the board client.
module Dfreview.Kind (isMilestoneIssue, isAmendment) where

import Data.Text (Text)
import qualified Data.Text as T
import Dfreview.GitHub (Issue (..))
import Dfreview.Regex (matches, regexI)

-- | The words of a scope amendment or an uplift vote count in the title
-- only: in a body they are as often a technical phrase or a staff note on
-- an amendment already merged.
amendmentWords :: Text -> Bool
amendmentWords title = matches amendmentRe title
  where
    amendmentRe = regexI "scope amendment|\\buplift\\b"

-- | A line that declares the issue an amendment: @Amends: #N@, in any bold.
amendsLine :: Text -> Bool
amendsLine text = matches amendsRe text
  where
    amendsRe = regexI "^[ \\t]*\\**amends:?\\**[ \\t]*#\\d+"

-- | Milestone titles, hand-made ones and the @Mileston@ typo included.
milestoneTitle :: Text -> Bool
milestoneTitle title = matches milestoneRe title
  where
    milestoneRe = regexI "\\bmilestone?s?\\b|\\bM\\d+[a-z]?\\b|\\bphase\\s*\\d+\\b"

-- | Whether the issue is a scope amendment or an uplift vote: the label
-- @amendment@, the title's words, or an @Amends: #N@ line in title or body.
isAmendment :: Issue -> Bool
isAmendment issue =
  labelAmendment || amendmentWords (issueTitle issue) || amendsLine (issueTitle issue) || bodyAmendment
  where
    labelAmendment = "amendment" `elem` map T.toLower (issueLabels issue)
    bodyAmendment
      | label "milestone-tracking" = False
      | otherwise = amendsLine (issueBody issue)
    label name = name `elem` map T.toLower (issueLabels issue)

-- | An issue with the label @milestone-tracking@ or a milestone title, and
-- not a proposal tracker or an amendment.
isMilestoneIssue :: Issue -> Bool
isMilestoneIssue issue =
  not (issueIsPull issue)
    && not (label "proposal-tracking")
    && not (isAmendment issue)
    && (label "milestone-tracking" || milestoneTitle (issueTitle issue))
  where
    label name = name `elem` map T.toLower (issueLabels issue)
