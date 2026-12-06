-- | The delivery report of a milestone issue: whether a text reads as one,
-- which of the issue's texts are it, and what the grantee said after it.
-- Everything here is decided on the text alone; the caller reads GitHub.
module Dfreview.Checks.Report
  ( -- * Is this a report?
    looksLikeReport

    -- * Which comments are the report
  , pickReport
  , laterComments
  , toReport
  ) where

import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (diffUTCTime)
import Dfreview.GitHub (Comment (..), Issue (..), isBotLogin)
import Dfreview.Markdown (linkUrl, links, ownText)
import Dfreview.Regex (Regex, matches, regexI)
import Dfreview.Text (lower)
import Dfreview.Types.Milestone (ReportComment (..))

-- | A bot account besides a GitHub App: the vote bot and the workflow's.
isBotAuthor :: Text -> Bool
isBotAuthor login = isBotLogin login || lower login `elem` ["git-vote", "github-actions"]

-- | A word that says work was delivered. A spec also says "deliverables";
-- a report says what was done.
deliveryWord :: Text -> Bool
deliveryWord = matches deliveryPattern
  where
    deliveryPattern =
      regexI "\\b(delivered|completed|evidence|released|is live|merged|shipped|delivery claim)\\b"

-- | A text a reader copies from the proposal or from someone else's
-- comment, which says whose words it holds. Such a text is a reply, not a
-- report.
quotesOtherPattern :: Regex
quotesOtherPattern = regexI "originally posted by"

quotesOther :: Text -> Bool
quotesOther = matches quotesOtherPattern

-- | Whether a text reads as a delivery report: it says something was
-- delivered, holds at least two links, and is nobody else's words quoted.
--
-- A quoted proposal can look like a report; the caller decides who wrote
-- the text.
looksLikeReport :: Text -> Bool
looksLikeReport body =
  not (quotesOther body')
    && deliveryWord body'
    && webLinks body' >= 2
  where
    body' = ownText body
    webLinks text = length [linkUrl link | link <- links text, isWeb (linkUrl link)]
    isWeb url = "http://" `T.isPrefixOf` url || "https://" `T.isPrefixOf` url

-- | A comment as the review reads it, with the time its text last changed:
-- a timestamp GitHub writes is only an edit when it is more than a second
-- after the creation, since GitHub rounds some to the same second.
toReport :: Comment -> ReportComment
toReport c =
  ReportComment
    { reportId = commentId c
    , reportAuthor = lower (commentAuthor c)
    , reportCreatedAt = commentCreatedAt c
    , reportEditedAt =
        if diffUTCTime (commentUpdatedAt c) (commentCreatedAt c) > 1
          then Just (commentUpdatedAt c)
          else Nothing
    , reportUrl = commentUrl c
    , reportBody = commentBody c
    }

-- | A comment that reads as a delivery report of the grantee: long enough
-- to be a report, in its own words, with a delivery word and a link, and
-- not a bot's.
reportLikeComment :: (Text -> Bool) -> Comment -> Bool
reportLikeComment isGrantee c =
  not (isBotAuthor (commentAuthor c))
    && isGrantee (lower (commentAuthor c))
    && not (quotesOther (commentBody c))
    && T.length (ownText (commentBody c)) > 300
    && deliveryWord (ownText (commentBody c))
    && any (isWeb . linkUrl) (links (ownText (commentBody c)))
  where
    isWeb url = "http://" `T.isPrefixOf` url || "https://" `T.isPrefixOf` url

-- | Where the delivery report stands on an issue: the issue body when the
-- author is a grantee and the body reads as a report (comment id 0), or
-- else the grantee's report-like comments, oldest first, so that a report
-- spread over several comments is read whole.
pickReport :: (Text -> Bool) -> Issue -> [Comment] -> [ReportComment]
pickReport isGrantee issue comments
  | isGrantee (lower (issueAuthor issue)) && looksLikeReport (issueBody issue) = [bodyReport]
  | otherwise = sortOn reportCreatedAt (map toReport (filter (reportLikeComment isGrantee) comments))
  where
    bodyReport =
      ReportComment
        { reportId = 0
        , reportAuthor = lower (issueAuthor issue)
        , reportCreatedAt = issueCreatedAt issue
        , reportEditedAt =
            if diffUTCTime (issueUpdatedAt issue) (issueCreatedAt issue) > 1
              then Just (issueUpdatedAt issue)
              else Nothing
        , reportUrl = issueUrl issue
        , reportBody = issueBody issue
        }

-- | The grantee's comments after the report: a change of plan the team
-- says when the report no longer holds.
laterComments :: (Text -> Bool) -> [ReportComment] -> [Comment] -> [ReportComment]
laterComments isGrantee reports comments = case reverse reports of
  [] -> []
  (lastReport : _) ->
    map toReport . filter (isAfter (reportAuthor lastReport) (reportId lastReport)) $ comments
  where
    isAfter author afterComment c =
      lower (commentAuthor c) == author
        && isGrantee (lower (commentAuthor c))
        && commentId c > afterComment
        && not (isBotAuthor (commentAuthor c))
