-- | The delivery report of a milestone issue: whether a text reads as one,
-- which of the issue's texts are it, what the grantee said after it, and
-- who else commented before it. Everything here is decided on the text
-- alone; the caller reads GitHub.
module Dfreview.Checks.Report
  ( -- * Is this a report?
    looksLikeReport
  , commentLooksLikeReport

    -- * Which comments are the report
  , bodyIsReport
  , pickReport
  , postedReport
  , unlinkedAuthors
  , unlinkedWords
  , laterComments
  , othersBefore
  , toReport
  , linksOfReport
  , ownWords
  ) where

import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, diffUTCTime)
import Dfreview.GitHub (Comment (..), Issue (..), isBotLogin)
import Dfreview.Markdown (linkUrl, links, ownText)
import Dfreview.Regex (Regex, matches, regexI)
import Dfreview.Text (code, sentenceList)
import Dfreview.Types.Milestone (OtherComment (..), ReportComment (..), reportAuthors)

-- | A bot account besides a GitHub App: the vote bot and the workflow's.
isBotAuthor :: Text -> Bool
isBotAuthor login = isBotLogin login || T.toLower login `elem` ["git-vote", "github-actions"]

-- | A word that says work was delivered. A spec also says "deliverables";
-- a report says what was done.
deliveryWordPattern :: Regex
deliveryWordPattern =
  regexI "\\b(delivered|completed|evidence|released|is live|merged|shipped|delivery claim)\\b"

deliveryWord :: Text -> Bool
deliveryWord = matches deliveryWordPattern

deliveryHintPattern :: Regex
deliveryHintPattern =
  regexI "\\b(delivery|deliverables?|submission|submitting|evidences|complete|milestone\\s*\\d|releases?|published|acceptance criteria|documentation of|available (at|here))\\b"

-- | A word that says a comment is about the delivery. It reads every word
-- of 'deliveryWord', which an issue body needs, and more: the body may be
-- the spec, which also speaks of deliverables, and a comment is not.
deliveryHint :: Text -> Bool
deliveryHint text = deliveryWord text || matches deliveryHintPattern text

-- | A text a reader copies from the proposal or from someone else's
-- comment, which says whose words it holds. Such a text is a reply, not a
-- report.
quotesOtherPattern :: Regex
quotesOtherPattern = regexI "originally posted by"

quotesOther :: Text -> Bool
quotesOther = matches quotesOtherPattern

-- | Whether a URL leads to a web page, as opposed to a local or relative path.
isWeb :: Text -> Bool
isWeb url = "http://" `T.isPrefixOf` url || "https://" `T.isPrefixOf` url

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

-- | A comment as the review reads it, with the time its text last changed.
toReport :: Comment -> ReportComment
toReport Comment{commentId, commentAuthor, commentCreatedAt, commentUpdatedAt, commentUrl, commentBody} =
  ReportComment
    { reportId = commentId
    , reportAuthor = T.toLower commentAuthor
    , reportCreatedAt = commentCreatedAt
    , reportEditedAt = editSince commentCreatedAt commentUpdatedAt
    , reportUrl = commentUrl
    , reportBody = commentBody
    }

-- | The issue body treated as a delivery report, using id 0 as a sentinel
-- to distinguish it from any comment.
issueToReport :: Maybe UTCTime -> Issue -> ReportComment
issueToReport bodyEdited Issue{issueAuthor, issueCreatedAt, issueUrl, issueBody} =
  ReportComment
    { reportId = 0
    , reportAuthor = T.toLower issueAuthor
    , reportCreatedAt = issueCreatedAt
    , reportEditedAt = bodyEdited >>= editSince issueCreatedAt
    , reportUrl = issueUrl
    , reportBody = issueBody
    }

-- | The time a text last changed, when that was an edit: a timestamp
-- GitHub writes is only an edit when it is more than a second after the
-- creation, since GitHub rounds some to the same second.
editSince :: UTCTime -> UTCTime -> Maybe UTCTime
editSince created changed
  | diffUTCTime changed created > 1 = Just changed
  | otherwise = Nothing

-- | The links of one report comment, in the order its text holds them.
-- Links inside text the comment quotes from someone else are left out.
linksOfReport :: ReportComment -> [Text]
linksOfReport = map linkUrl . links . ownText . reportBody

-- | What comments say in their author's own words, as one text. The lines
-- quoted from someone else are left out.
ownWords :: [ReportComment] -> Text
ownWords = T.intercalate "\n\n" . map (ownText . reportBody)

-- | Whether a comment reads as a delivery report, whoever wrote it: long
-- enough to be a report, in its own words, about the delivery and with a
-- link.
commentLooksLikeReport :: Text -> Bool
commentLooksLikeReport body =
  not (quotesOther body)
    && T.length own > 300
    && deliveryHint own
    && any (isWeb . linkUrl) (links own)
  where
    own = ownText body

-- | A comment that reads as a delivery report of the grantee, and not a
-- bot's.
reportLikeComment :: (Text -> Bool) -> Comment -> Bool
reportLikeComment isGrantee Comment{commentAuthor, commentBody} =
  not (isBotAuthor commentAuthor)
    && isGrantee (T.toLower commentAuthor)
    && commentLooksLikeReport commentBody

-- | Whether the issue's body is the delivery report: its author is a
-- grantee and it reads as a report.
bodyIsReport :: (Text -> Bool) -> Issue -> Bool
bodyIsReport isGrantee Issue{issueAuthor, issueBody} = isGrantee (T.toLower issueAuthor) && looksLikeReport issueBody

-- | Where the delivery report stands on an issue: the issue body when that
-- is the report ('bodyIsReport', comment id 0), or else the grantee's
-- report-like comments, oldest first, so that a report spread over several
-- comments is read whole. The body was last edited at the time given: the
-- issue's own last change moves with every comment.
pickReport :: (Text -> Bool) -> Maybe UTCTime -> Issue -> [Comment] -> [ReportComment]
pickReport isGrantee bodyEdited issue comments
  | bodyIsReport isGrantee issue = [issueToReport bodyEdited issue]
  | otherwise = sortOn reportCreatedAt . map toReport $ filter (reportLikeComment isGrantee) comments

-- | Whether this login wrote a delivery report on the issue that the review
-- would read if the login were in the grantee set: what a listed reviewer's
-- @/verify \@login@ needs to link it to the grant. No bot did, since the
-- grantee set never holds one.
postedReport :: (Text -> Bool) -> Issue -> [Comment] -> Text -> Bool
postedReport isGrantee issue comments login =
  not (isBotAuthor login)
    && account `elem` map reportAuthor (pickReport (\author -> author == account || isGrantee author) Nothing issue comments)
  where
    account = T.toLower login

-- | The accounts outside the grant that posted a delivery report on an
-- issue where the grantee set posted none: whom a listed reviewer's
-- @/verify \@login@ would link. By login in lower case, each once, the
-- oldest report first, and never a bot nor one of the given reviewers and
-- champions. The given reports are the grantee set's, as 'pickReport'
-- finds them.
unlinkedAuthors :: [Text] -> [ReportComment] -> Issue -> [Comment] -> [Text]
unlinkedAuthors reviewers reports issue comments
  | null reports = reportAuthors (pickReport outside Nothing issue comments)
  | otherwise = []
  where
    outside login = login `notElem` reviewers && not (isBotAuthor login)

-- | What the review's header and its delivery check both say of the
-- accounts 'unlinkedAuthors' gives: their logins, as code, so that nobody
-- is tagged, and that their report was not read.
unlinkedWords :: [Text] -> Text
unlinkedWords accounts = sentenceList (map code accounts) <> ", not linked to the grant, not read"

-- | The grantee's comments after the report: a change of plan the team
-- says when the report no longer holds.
laterComments :: [ReportComment] -> [Comment] -> [ReportComment]
laterComments reports comments = case reverse reports of
  [] -> []
  (ReportComment{reportAuthor, reportId} : _) ->
    map toReport . filter (isAfter reportAuthor reportId) $ comments
  where
    isAfter author afterId Comment{commentAuthor, commentId} =
      T.toLower commentAuthor == author
        && commentId > afterId
        && not (isBotAuthor commentAuthor)

-- | The comments posted before the report by accounts other than a bot or
-- one that takes part in the delivery or its review, each by its author and
-- address: an adopter may have confirmed there.
othersBefore :: (Text -> Bool) -> [ReportComment] -> [Comment] -> [OtherComment]
othersBefore takesPart reports comments = case reports of
  [] -> []
  (ReportComment{reportCreatedAt} : _) ->
    [ OtherComment{otherAuthor = commentAuthor, otherUrl = commentUrl}
    | Comment{commentAuthor, commentCreatedAt, commentUrl} <- comments
    , commentCreatedAt < reportCreatedAt
    , not (isBotAuthor commentAuthor)
    , not (takesPart (T.toLower commentAuthor))
    ]
