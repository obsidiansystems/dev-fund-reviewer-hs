-- | Tests of the list of an issue's marks: who made each, which line of the
-- report it names, and the line the export writes for it; and of finding
-- them, with the measure, in a page of comments as GitHub gives it.
module Dfreview.Marks.IssueSpec (spec) where

import Data.Aeson (Value (..), decode, eitherDecodeFileStrict', toJSON, withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.GitHub (Comment (..), isBotLogin)
import Dfreview.Marks (KindStats (..), LineKind (..), MarkSummary (..), MarkedBy (..), PostedLine (..), postedLines)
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

-- | The kind the export gives the line a mark names.
exportedKind :: MarkEntry -> Maybe Value
exportedKind entry = parseMaybe (withObject "mark" (\o -> o .: "line" >>= (.: "kind"))) (toJSON entry)

-- | A page of an issue's comments, as GitHub's REST API gives it. It is
-- written by hand, since no bot comment with marks exists on GitHub yet;
-- the bot's two reports are in the form the bot writes them, with the line
-- ids it gives.
pagePath :: FilePath
pagePath = "test/fixtures/marks/comments.json"

-- | On that page Carol is a listed reviewer outside the teams, Bob, the
-- grantee, is listed too, Dave is Obsidian staff and Eve is not listed.
pagePeople :: People
pagePeople = People (Map.fromList [listed "bob-dev" Nothing, listed "carol-sig" Nothing, listed "dave-staff" (Just Obsidian)])

-- | Each kind of line, with how many the report has and how many were
-- marked wrong.
counts :: MarkSummary -> [(LineKind, Int, Int)]
counts summary = [(statsKind row, statsPosted row, statsMarked row) | row <- summaryKinds summary]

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
    it "says when the bot edited its report after the mark" $
      map entryReportEditedSince (listMarks people [] 12 (UTCTime (fromGregorian 2026 1 2) 0) (postedLines report) [wrong 6 "alice" "abc123" ""])
        `shouldBe` [True]

  describe "heldOutRefusal" $ do
    it "refuses an issue of the draw's guard list, a held-out issue or a twin of one" $
      heldOutRefusal (Just (Set.fromList [12, 30])) 12
        `shouldBe` Just "# 12 is held out or a twin of a held-out issue, and nothing used for calibration may come from one (docs/calibration.md)"
    it "takes any other issue, and every issue while there is no draw" $ do
      heldOutRefusal (Just (Set.fromList [30])) 12 `shouldBe` Nothing
      heldOutRefusal Nothing 12 `shouldBe` Nothing

  describe "the export" $ do
    it "writes a mark as a line of the prototype's marks.jsonl, without the fields it has no value for" $
      decode exported `shouldBe` Just (toJSON (listMarks people [] 12 reportEdited (postedLines report) [wrong 7 "alice" "abc123" "the link is dead"]))
    it "gives a line a kind only when it is a verdict, a heads-up or a code check" $
      map exportedKind (listMarks people [] 12 reportEdited (postedLines report) [wrong 8 "alice" target "" | target <- ["abc123", "def456", "bbb222", "aaa111"]])
        `shouldBe` [Just "verdict", Just "heads-up", Just "code-check", Just Null]

  describe "marksOfComments, on a page of comments as GitHub gives it" $ do
    page <- runIO (eitherDecodeFileStrict' pagePath :: IO (Either String [Comment]))
    case page of
      Left err -> it "reads the page" $ expectationFailure err
      Right comments -> do
        let marksOn = marksOfComments pagePeople "dev-fund-reviewer[bot]" ["bob-dev"] 90001
        it "counts against the oldest bot comment with the marker, and only the marks of a listed reviewer outside the teams and the grant" $
          fmap (counts . fst) (marksOn comments)
            `shouldBe` Right [(VerdictLine, 1, 1), (HeadsUpLine, 1, 0), (GateLine, 1, 0), (EvidenceLine, 0, 0), (CodeCheckLine, 1, 0), (RunLine, 1, 0), (OtherLine, 0, 0)]
        it "lists the mark of every person, and no comment of the bot's own" $
          fmap (map seen . snd) (marksOn comments)
            `shouldBe` Right
              [ ("carol-sig", ByReviewer, Just "29560f")
              , ("dave-staff", ByTeam, Just "a1eeef")
              , ("bob-dev", ByGrantee, Just "1b8740")
              , ("eve-other", ByOther, Just "d47b8f")
              , ("carol-sig", ByReviewer, Nothing)
              ]
        it "describes each mark by its link, who made it and who they are, and the line it names" $
          fmap (map describeMark . snd) (marksOn comments)
            `shouldBe` Right
              [ "https://github.com/canton-foundation/canton-dev-fund/issues/90001#issuecomment-7000000004 carol-sig (listed reviewer) marked 29560f (VerdictLine D1)"
              , "https://github.com/canton-foundation/canton-dev-fund/issues/90001#issuecomment-7000000005 dave-staff (team staff) marked a1eeef (RunLine)"
              , "https://github.com/canton-foundation/canton-dev-fund/issues/90001#issuecomment-7000000006 bob-dev (grantee) marked A1 (HeadsUpLine A1)"
              , "https://github.com/canton-foundation/canton-dev-fund/issues/90001#issuecomment-7000000007 eve-other (not listed) marked d47b8f (CodeCheckLine)"
              , "https://github.com/canton-foundation/canton-dev-fund/issues/90001#issuecomment-7000000008 carol-sig (listed reviewer) marked 0efa9b (no line of the report)"
              ]
        it "stops on an issue with no bot comment" $
          marksOn (filter (not . isBotLogin . commentAuthor) comments)
            `shouldBe` Left "# 90001 has no bot comment to count marks against"
