-- | The delivery report of a milestone issue: whether a text reads as one,
-- which of the issue's texts are it, what the grantee said before and after
-- it, and what other accounts said before it. Everything here is decided on
-- the text alone; the caller reads GitHub.
module Dfreview.Checks.Report
  ( -- * Is this a report?
    looksLikeReport
  , commentLooksLikeReport

    -- * Which comments are the report
  , bodyIsReport
  , pickReport
  , orShortComments
  , postedReport
  , unlinkedAuthors
  , unlinkedWords
  , unlinkedCommenters
  , bareComments
  , laterComments
  , earlierComments
  , othersBefore
  , cutOthers
  , othersCap
  , toReport
  , linksOfReport
  , ownWords
  ) where

import Control.Monad (guard)
import Data.List (sortOn)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime, diffUTCTime)
import Dfreview.Checks.Url (LinkKind (..), classifyLink, isWeb)
import Dfreview.GitHub (Comment (..), Issue (..), isBotLogin)
import Dfreview.Markdown (images, inMarkdown, linkUrl, links, ownText, visible, withoutImages)
import Dfreview.Regex (Regex, matches, regexI)
import Dfreview.Text (code, cut, onlyCommand, sentenceList)
import Dfreview.Types.Milestone (ReportComment (..), reportAuthors)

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
    body' = ownText (inMarkdown body)
    webLinks text = length [linkUrl link | link <- links text, isWeb (linkUrl link)]

-- | A comment as the review reads it, its HTML blocks in Markdown, with the
-- time its text last changed.
toReport :: Comment -> ReportComment
toReport Comment{commentId, commentAuthor, commentCreatedAt, commentUpdatedAt, commentUrl, commentBody} =
  ReportComment
    { reportId = commentId
    , reportAuthor = T.toLower commentAuthor
    , reportCreatedAt = commentCreatedAt
    , reportEditedAt = editSince commentCreatedAt commentUpdatedAt
    , reportUrl = commentUrl
    , reportBody = inMarkdown commentBody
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
    , reportBody = inMarkdown issueBody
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
-- link or a picture.
commentLooksLikeReport :: Text -> Bool
commentLooksLikeReport = readsAsReport . inMarkdown

-- | The same of a comment whose HTML blocks are in Markdown already.
readsAsReport :: Text -> Bool
readsAsReport = maybe False isReport . ownWithEvidence
  where
    -- the tag of an attached picture alone has some 130 characters
    isReport own = T.length (withoutImages own) > 300 && deliveryHint own

-- | The own words of a comment in Markdown, when they give a link or show a
-- picture and it is not someone else's comment quoted.
ownWithEvidence :: Text -> Maybe Text
ownWithEvidence body = own <$ guard (not (quotesOther body) && givesEvidence own)
  where
    own = ownText body

-- | Whether a text gives a link or shows a picture.
givesEvidence :: Text -> Bool
givesEvidence text = any (isWeb . linkUrl) (links text <> images text)

-- | The grantee's comments whose text in Markdown passes the test, oldest
-- first, and none of a bot.
granteeComments :: (Text -> Bool) -> (Text -> Bool) -> [Comment] -> [ReportComment]
granteeComments passes isGrantee comments =
  sortOn
    reportCreatedAt
    [ report
    | comment@Comment{commentAuthor} <- comments
    , not (isBotAuthor commentAuthor)
    , isGrantee (T.toLower commentAuthor)
    , let report = toReport comment
    , passes (reportBody report)
    ]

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
  | otherwise = granteeComments readsAsReport isGrantee comments

-- | The given report of the grantee or, when there is none, the grantee's
-- comments with a link or a picture, however short. Such a comment starts no
-- review by itself.
orShortComments :: (Text -> Bool) -> [Comment] -> [ReportComment] -> [ReportComment]
orShortComments isGrantee comments reports
  | null reports = granteeComments (isJust . ownWithEvidence) isGrantee comments
  | otherwise = reports

-- | Whether this login wrote a delivery report on the issue that the review
-- would read if the login were in the grantee set or, while that set has no
-- report, a comment with a link or a picture: what a listed reviewer's
-- @/verify \@login@ needs to link it to the grant. No bot did, since the
-- grantee set never holds one. Such a comment counts here also beside a
-- report by another account outside the grant, though the review then reads
-- none.
postedReport :: (Text -> Bool) -> Issue -> [Comment] -> Text -> Bool
postedReport isGrantee issue comments login =
  not (isBotAuthor login)
    && account `elem` map reportAuthor (orShortComments wouldBeGrantee comments reports)
  where
    account = T.toLower login
    wouldBeGrantee author = author == account || isGrantee author
    reports = pickReport wouldBeGrantee Nothing issue comments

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

-- | The accounts not linked to the grant that posted a comment with a link
-- or a picture, however short, while the review reads nothing as the
-- delivery: the team's may be among them. By login in lower case, each once,
-- and never a bot nor a grantee. The newest comment comes first, since a
-- person starts such a review after the delivery, and an adopter may have
-- confirmed before it. The given reports are those the review reads, as
-- 'orShortComments' gives them.
unlinkedCommenters :: (Text -> Bool) -> [ReportComment] -> [Comment] -> [Text]
unlinkedCommenters isGrantee reports comments
  | null reports = reportAuthors (reverse (orShortComments (not . isGrantee) comments reports))
  | otherwise = []

-- | The addresses of the grantee's comments with neither a link nor a
-- picture, oldest first, while the review reads nothing as the delivery: one
-- of them may be meant as the report. One that is only a command, such as the
-- @/verify@ that started the review, is not. The given reports are those the
-- review reads, as 'orShortComments' gives them.
bareComments :: (Text -> Bool) -> [ReportComment] -> [Comment] -> [Text]
bareComments isGrantee reports comments
  | null reports = map reportUrl (granteeComments bare isGrantee comments)
  | otherwise = []
  where
    bare body = not (givesEvidence body || onlyCommand body)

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

-- | The grantee's comments before the last one of the report that are no
-- part of it: the team, and not only the report's author as in
-- 'laterComments', may have posted there what an item asks for. One of the
-- given reviewers and champions can be in the grantee set, and speaks for
-- the team only when the report is theirs.
earlierComments :: (Text -> Bool) -> [Text] -> [ReportComment] -> [Comment] -> [ReportComment]
earlierComments isGrantee reviewers reports comments =
  [ earlier
  | earlier <- granteeComments (const True) speaksForTeam comments
  , any ((reportId earlier <) . reportId) reports
  , earlier `notElem` reports
  ]
  where
    speaksForTeam login = isGrantee login && (login `notElem` reviewers || login `elem` authors)
    authors = reportAuthors reports

-- | The comments posted before the report by accounts other than a bot, the
-- grantee or, given in lower case, a reviewer: an adopter may have confirmed
-- there. A reviewer's comment that the report links is among them, since
-- people of a team that adopts the work can also be reviewers. What a text
-- hides is taken out before 'cutOthers', since a cut inside an HTML comment
-- would show it.
othersBefore :: (Text -> Bool) -> [Text] -> [ReportComment] -> [Comment] -> [ReportComment]
othersBefore isGrantee reviewers reports comments = case reports of
  [] -> []
  (ReportComment{reportCreatedAt} : _) ->
    cutOthers
      [ report{reportBody = visible (reportBody report)}
      | comment@Comment{commentId, commentAuthor, commentCreatedAt} <- comments
      , commentCreatedAt < reportCreatedAt
      , not (isBotAuthor commentAuthor)
      , let author = T.toLower commentAuthor
      , not (isGrantee author)
      , author `notElem` reviewers || commentId `elem` linked
      , let report = toReport comment
      ]
  where
    linked = [ident | LinkIssueComment _ ident <- map classifyLink (concatMap linksOfReport reports)]

-- | The comments of other accounts as they are while their texts have at
-- most 'othersCap' characters together, and else each cut at an equal share.
cutOthers :: [ReportComment] -> [ReportComment]
cutOthers others
  | sum (map (T.length . reportBody) others) <= othersCap = others
  | otherwise = [other{reportBody = cut share (reportBody other)} | other <- others]
  where
    share = othersCap `div` length others

-- | The most characters that the comments of other accounts have together,
-- since any account can post them: in @checks.json@, which the test host
-- takes up to a size, and in the model's view of the report, which is cut at
-- 200,000.
othersCap :: Int
othersCap = 120_000
