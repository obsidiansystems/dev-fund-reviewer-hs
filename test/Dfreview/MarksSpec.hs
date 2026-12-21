-- | Tests of the mark measure: how a mark is read, which lines of the bot
-- comment carry ids, and which marks count toward Milestone 3.
module Dfreview.MarksSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Marks
import Dfreview.Marks.Command (Mark (..), parseMark)
import Dfreview.Types.People (People (..), Person (..), Role (..), Team (..))
import Test.Hspec

report :: Text
report =
  T.unlines
    [ "<!-- dev-fund-reviewer -->"
    , "<!-- dfreview:state {\"v\":1,\"issue\":1} -->"
    , "## Milestone review: a milestone"
    , "### Criteria"
    , "- `abc123` **D1** The deliverable: **Met**. Sources: `def456`."
    , "- `def456` **A2** The quality: **Heads-up**. Checked: the code."
    , "  - a gap below the heads-up"
    , "### Findings from the code checks (1)"
    , "- `aabbcc` **Blocker**: the file is missing."
    , "### Runs"
    , "- `112233` Run r1, `go test`."
    , "### Gates"
    , "- `445566` `G1` **The gate**: Pass."
    ]

-- | An evidence check after that report. It names A2, which has a heads-up
-- line, and A3, which has no verdict or heads-up line.
evidence :: Text
evidence =
  T.unlines
    [ "### Evidence check: incomplete"
    , "- `aaa111` **Evidence for each acceptance criterion.** The report gives none for A2."
    , "- `bbb222` **Proof that the steps ran.** The report gives none for A3."
    ]

people :: People
people =
  People
    ( Map.fromList
        [ ("alice", Person "alice" Nothing [Sig] [] Nothing)
        , ("bob", Person "bob" Nothing [Sig] [] (Just Ftp))
        , ("carol", Person "carol" Nothing [Sig] [] Nothing)
        ]
    )

spec :: Spec
spec = do
  describe "parseMark" $ do
    it "reads a line id" $
      parseMark "/wrong abc123" `shouldBe` Just (Mark "abc123" "")
    it "reads a criterion label and its reason" $
      parseMark "/wrong A1 the link is dead" `shouldBe` Just (Mark "A1" "the link is dead")
    it "keeps the reason from later lines, without quoted text" $
      parseMark "/wrong D2 because\n> quoted\nand more" `shouldBe` Just (Mark "D2" "because and more")
    it "refuses anything else" $
      parseMark "wrong abc123" `shouldBe` Nothing

  describe "postedLines" $ do
    it "finds the ids that lead lines, with their section and label" $
      postedLines report
        `shouldBe` [ PostedLine "abc123" VerdictLine (Just "D1")
                   , PostedLine "def456" HeadsUpLine (Just "A2")
                   , PostedLine "aabbcc" CodeCheckLine Nothing
                   , PostedLine "112233" RunLine Nothing
                   , PostedLine "445566" GateLine Nothing
                   ]
    it "counts an id once, however often it appears" $
      postedLines (report <> "\n- `abc123` again") `shouldSatisfy` \found -> length (filter ((== "abc123") . postedLineId) found) == 1
    it "skips fenced code" $
      postedLines (report <> "\n```\n- `999999` not a line\n```") `shouldSatisfy` \found -> all ((/= "999999") . postedLineId) found

  describe "markedBy" $
    it "takes team staff before a grantee, and a grantee who is not listed, matching logins without case" $
      map (markedBy people ["bob", "DAVE"]) ["bob", "Dave"] `shouldBe` [ByTeam, ByGrantee]

  describe "markedLine" $
    it "names the line with the id, whatever its kind, and for a criterion label only its verdict or heads-up line" $
      map (fmap postedLineId . markedLine (postedLines (report <> evidence))) [Mark "112233" "", Mark "D1" "", Mark "A2" "", Mark "A3" ""]
        `shouldBe` [Just "112233", Just "abc123", Just "def456", Nothing]

  describe "summarize" $ do
    it "counts each line once for listed reviewers outside the teams and the grant" $ do
      let posted = postedLines report
          marks =
            [ ("alice", Mark "abc123" "")
            , ("alice", Mark "abc123" "again")
            , ("bob", Mark "abc123" "")
            , ("carol", Mark "def456" "")
            , ("dave", Mark "aabbcc" "")
            , ("alice", Mark "A2" "")
            ]
          summary = summarize people ["carol"] posted marks
      lookupKind VerdictLine summary `shouldBe` KindStats VerdictLine 1 1 1.0
      lookupKind HeadsUpLine summary `shouldBe` KindStats HeadsUpLine 1 1 1.0
      lookupKind CodeCheckLine summary `shouldBe` KindStats CodeCheckLine 1 0 0.0
    it "counts a mark against the one line it names" $ do
      let summary = summarize people [] (postedLines (report <> evidence)) [("alice", Mark "A2" ""), ("alice", Mark "A3" "")]
      lookupKind HeadsUpLine summary `shouldBe` KindStats HeadsUpLine 1 1 1.0
      lookupKind EvidenceLine summary `shouldBe` KindStats EvidenceLine 2 0 0.0

lookupKind :: LineKind -> MarkSummary -> KindStats
lookupKind kind summary =
  case [row | row <- summaryKinds summary, statsKind row == kind] of
    [row] -> row
    _ -> KindStats kind 0 0 0
