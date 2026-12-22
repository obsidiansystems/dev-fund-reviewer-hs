-- | The @\/wrong@ marks of one issue, for both teams to answer: the comment
-- that makes each, who made it and who they are on the issue, and the line
-- of the report it names. 'marksOfComments' finds them, with the measure
-- of "Dfreview.Marks", in the issue's comments. 'heldOutRefusal' keeps a
-- held-out issue out of both.
module Dfreview.Marks.Issue
  ( MarkEntry (..)
  , listMarks
  , describeMark
  , marksOfComments
  , heldOutRefusal
  ) where

import Data.Aeson (ToJSON (..), object, (.=))
import Data.Maybe (maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (Comment (..))
import Dfreview.Marks (LineKind (..), MarkSummary, MarkedBy (..), PostedLine (..), markedBy, markedLine, postedLines, summarize)
import Dfreview.Marks.Command (Mark (..), parseMark)
import Dfreview.State (findBotComment)
import Dfreview.Types.People (People)

-- | One mark: the issue and the comment it is in, what it names and why,
-- who made it, and the line of the report it names.
data MarkEntry = MarkEntry
  { entryIssue :: Int
  , entryComment :: Comment
  , entryMark :: Mark
  , entryStanding :: MarkedBy
  , entryLine :: Maybe PostedLine
  -- ^ None when the report has no line with the id the mark names, or no
  -- verdict or heads-up line of the criterion it names.
  , entryReportEditedSince :: Bool
  -- ^ The bot edited its report after the mark, so the line may read
  -- differently now.
  }
  deriving stock (Eq, Show)

-- | A mark as one line of the prototype's @marks.jsonl@. This version has
-- no value for the rest of that format, so it leaves out a line's verdict,
-- text and check and whether a later run dropped it, whether a measurement
-- reviewer made the mark, and the teams' answer.
instance ToJSON MarkEntry where
  toJSON entry =
    object
      [ "v" .= (1 :: Int)
      , "repo" .= fundRepo
      , "issue" .= entryIssue entry
      , "line" .= fmap lineObject (entryLine entry)
      , "mark" .= markObject
      ]
    where
      comment = entryComment entry
      mark = entryMark entry
      lineObject line = object ["id" .= postedLineId line, "kind" .= kindName (postedLineKind line), "criterion" .= postedLineLabel line]
      markObject =
        object
          [ "comment" .= commentId comment
          , "url" .= commentUrl comment
          , "by" .= commentAuthor comment
          , "at" .= commentCreatedAt comment
          , "target" .= markTarget mark
          , "standing" .= entryStanding entry
          , "reason" .= markReason mark
          , "reportEditedSince" .= entryReportEditedSince entry
          ]

-- | A line's kind as the prototype's export names it. It gave a kind only
-- to verdicts, heads-ups and code checks.
kindName :: LineKind -> Maybe Text
kindName = \case
  VerdictLine -> Just "verdict"
  HeadsUpLine -> Just "heads-up"
  CodeCheckLine -> Just "code-check"
  GateLine -> Nothing
  EvidenceLine -> Nothing
  RunLine -> Nothing
  OtherLine -> Nothing

-- | Each mark, in the order of its comment, with who made it on this issue
-- and the line of the report it names ('markedLine'). The time is when the
-- bot last edited the report.
listMarks :: People -> [Text] -> Int -> UTCTime -> [PostedLine] -> [(Comment, Mark)] -> [MarkEntry]
listMarks people grantees issue reportEdited posted marks =
  [ MarkEntry
      { entryIssue = issue
      , entryComment = comment
      , entryMark = mark
      , entryStanding = markedBy people grantees (commentAuthor comment)
      , entryLine = markedLine posted mark
      , entryReportEditedSince = reportEdited > commentCreatedAt comment
      }
  | (comment, mark) <- marks
  ]

-- | A mark as @dfreview marks@ lists it: its link, who made it and who they
-- are on the issue, and what it names and the line that is. It leaves out
-- the reason, which anyone can write and which could hold a terminal's
-- control codes; the link and the JSON line, which escapes it, show it.
describeMark :: MarkEntry -> Text
describeMark entry =
  T.unwords [commentUrl comment, commentAuthor comment, "(" <> standingWords (entryStanding entry) <> ")", "marked", markTarget (entryMark entry), lineWords]
  where
    comment = entryComment entry
    lineWords = case entryLine entry of
      Nothing -> "(no line of the report)"
      Just line -> "(" <> T.unwords (T.pack (show (postedLineKind line)) : maybeToList (postedLineLabel line)) <> ")"
    standingWords = \case
      ByReviewer -> "listed reviewer"
      ByGrantee -> "grantee"
      ByTeam -> "team staff"
      ByOther -> "not listed"

-- | The measure and the marks of one issue's bot comment, from the issue's
-- comments. The report is the oldest bot comment that starts with the
-- marker, as the state reads it, and no comment of the bot's own is a mark.
marksOfComments :: People -> Text -> [Text] -> Int -> [Comment] -> Either Text (MarkSummary, [MarkEntry])
marksOfComments people botLogin grantees issue comments = do
  report <- maybe (Left ("# " <> T.pack (show issue) <> " has no bot comment to count marks against")) Right (findBotComment botLogin comments)
  let posted = postedLines (commentBody report)
      marks =
        [ (comment, mark)
        | comment <- comments
        , T.toLower (commentAuthor comment) /= T.toLower botLogin
        , Just mark <- [parseMark (commentBody comment)]
        ]
  pure (summarize people grantees posted [(commentAuthor comment, mark) | (comment, mark) <- marks], listMarks people grantees issue (commentUpdatedAt report) posted marks)

-- | Why the marks of an issue may not be read, if it is one of the held-out
-- issues or their twins. The marks are calibration data, and none may come
-- from a held-out issue or a twin of one (docs/calibration.md). While
-- there is no draw, no issue is held out.
heldOutRefusal :: Maybe (Set Int) -> Int -> Maybe Text
heldOutRefusal heldOut issue
  | maybe False (Set.member issue) heldOut = Just ("# " <> T.pack (show issue) <> " is held out or a twin of a held-out issue, and nothing used for calibration may come from one (docs/calibration.md)")
  | otherwise = Nothing
