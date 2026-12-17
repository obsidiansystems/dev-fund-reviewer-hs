-- | Tests of the list of an issue's marks: who made each, which line of the
-- report it names, and the line the export writes for it.
module Dfreview.Marks.IssueSpec (spec) where

import Data.Aeson (decode, toJSON)
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.GitHub (Comment (..))
import Dfreview.Marks (MarkedBy (..), PostedLine (..), postedLines)
import Dfreview.Marks.Command (Mark (..))
import Dfreview.Marks.Issue
import Dfreview.Types.People (People (..), Person (..), Role (..), Team (..))
import Test.Hspec

-- | A report whose evidence check names A2 before the criteria do, and
-- whose code check quotes D2, which has no verdict or heads-up line.
report :: Text
report =
  T.unlines
    [ "### Evidence check: incomplete"
    , "- `aaa111` **Evidence for each acceptance criterion.** The report gives none for A2."
    , "### Criteria"
    , "- `abc123` **D1** The deliverable: **Met**. Sources: `def456`."
    , "- `def456` **A2** The quality: **Heads-up**. Checked: the code."
    , "### Findings from the code checks (1)"
    , "- `bbb222` **Claim on line 4 of the delivery report.** The report states \"D2 is live\". MS-CLAIM, a tool rule"
    ]

-- | When the bot last edited that report: when its marks were made.
reportEdited :: UTCTime
reportEdited = UTCTime (fromGregorian 2026 1 1) 0

-- | A listed reviewer with role sig, of a team or of none.
listed :: Text -> Maybe Team -> (Text, Person)
listed login team = (login, Person{personLogin = login, personName = Nothing, personRoles = [Sig], personOrgs = [], personTeam = team})

-- | Alice and Carol are listed reviewers outside the teams, Bob is FTP
-- staff, and Dave is not listed.
people :: People
people = People (Map.fromList [listed "alice" Nothing, listed "bob" (Just Ftp), listed "carol" Nothing])

-- | Who made a mark, who they are on the issue, and the id of the line it
-- names.
seen :: MarkEntry -> (Text, MarkedBy, Maybe Text)
seen entry = (commentAuthor (entryComment entry), entryStanding entry, postedLineId <$> entryLine entry)

-- | A @/wrong@ comment on issue 12 and the mark it makes.
wrong :: Int -> Text -> Text -> Text -> (Comment, Mark)
wrong ident author target reason = (comment, Mark{markTarget = target, markReason = reason})
  where
    comment =
      Comment
        { commentId = ident
        , commentAuthor = author
        , commentBody = "/wrong " <> target <> " " <> reason
        , commentCreatedAt = UTCTime (fromGregorian 2026 1 1) 0
        , commentUpdatedAt = UTCTime (fromGregorian 2026 1 1) 0
        , commentUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/12#issuecomment-" <> T.pack (show ident)
        , commentNodeId = ""
        }

-- | What the export writes for Alice's mark on the D1 line.
exported :: BL.ByteString
exported =
  "[{\"v\": 1, \"repo\": \"canton-foundation/canton-dev-fund\", \"issue\": 12,\
  \ \"line\": {\"id\": \"abc123\", \"kind\": \"verdict\", \"criterion\": \"D1\"},\
  \ \"mark\": {\"comment\": 7, \"url\": \"https://github.com/canton-foundation/canton-dev-fund/issues/12#issuecomment-7\",\
  \ \"by\": \"alice\", \"at\": \"2026-01-01T00:00:00Z\", \"target\": \"abc123\", \"standing\": \"reviewer\", \"reason\": \"the link is dead\", \"reportEditedSince\": false}}]"

spec :: Spec
spec = do
  describe "listMarks" $ do
    it "says who made each mark and which line of the report it names" $ do
      let marks = [wrong 1 "alice" "abc123" "", wrong 2 "bob" "abc123" "", wrong 3 "carol" "A2" "", wrong 4 "dave" "999999" ""]
      map seen (listMarks people ["carol"] 12 reportEdited (postedLines report) marks)
        `shouldBe` [("alice", ByReviewer, Just "abc123"), ("bob", ByTeam, Just "abc123"), ("carol", ByGrantee, Just "def456"), ("dave", ByOther, Nothing)]
    it "names no line for a criterion label that has no verdict or heads-up line, though a code check quotes it" $
      map seen (listMarks people [] 12 reportEdited (postedLines report) [wrong 5 "alice" "D2" ""])
        `shouldBe` [("alice", ByReviewer, Nothing)]

  describe "the export" $
    it "writes a mark as a line of the prototype's marks.jsonl, without the fields it has no value for" $
      decode exported `shouldBe` Just (toJSON (listMarks people [] 12 reportEdited (postedLines report) [wrong 7 "alice" "abc123" "the link is dead"]))
