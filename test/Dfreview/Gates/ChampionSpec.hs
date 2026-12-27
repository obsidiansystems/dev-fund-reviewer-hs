-- | Tests of the champion gate's pure decision.
module Dfreview.Gates.ChampionSpec (spec, readableBoard) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (UTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeOrError)
import Dfreview.Board (BoardRead, BoardView (..), StatusChange (..))
import Dfreview.Gates.Champion (ChampionFacts (..), ChampionSettings (..), commentSigns, decide, entryMove, onlyCommand, stayMoves)
import Dfreview.GitHub (Comment (..))
import Dfreview.Types.Gate (GateResult (..), Level (..))
import Test.Hspec (Spec, describe, it, shouldBe)

spec :: Spec
spec = do
  describe "decide" $ do
    it "passes when a champion moved the milestone to the endorsed status" $ do
      let facts =
            factsWith
              { champBoard =
                  Right
                    readableBoard
                      { viewCurrentStatus = Just "Ready for Vote"
                      , viewStatusChanges =
                          [ move "2026-11-01T10:00:00Z" "Ready for Vote" "champion"
                          ]
                      }
              }
          result = decide settings facts
       in do
            gateLevel result `shouldBe` GatePass
            gateSummary result `shouldBe` "champion, the champion, moved this milestone to Ready for Vote on 2026-11-01."

    it "passes when a champion moved it to a later status" $ do
      let facts =
            factsWith
              { champBoard =
                  Right
                    readableBoard
                      { viewCurrentStatus = Just "Milestone Approved"
                      , viewStatusChanges =
                          [ move "2026-11-01T10:00:00Z" "Milestone Approved" "champion"
                          , move "2026-10-31T10:00:00Z" "Ready for Vote" "champion"
                          ]
                      }
              }
       in gateLevel (decide settings facts) `shouldBe` GatePass

    -- Someone else, often the grantee, moves the milestone into the endorsed
    -- column and a champion moves it on: the later move is the champion's
    -- sign, and the entry move alone does not show it.
    it "passes when a champion moved it on after someone else moved it in" $ do
      let facts =
            factsWith
              { champBoard =
                  Right
                    readableBoard
                      { viewCurrentStatus = Just "Milestone Approved"
                      , viewStatusChanges =
                          [ move "2026-11-04T10:00:00Z" "Milestone Approved" "champion"
                          , move "2026-11-01T10:00:00Z" "Ready for Vote" "grantee"
                          ]
                      }
              }
          result = decide settings facts
       in do
            gateLevel result `shouldBe` GatePass
            gateSummary result `shouldBe` "champion, the champion, moved this milestone to Milestone Approved on 2026-11-04."

    it "passes when a champion commented after the delivery report" $ do
      let facts =
            factsWith
              { champBoard = Right readableBoard{viewCurrentStatus = Just "In Progress", viewStatusChanges = []}
              , champComments = [("champion", at "2026-11-05T09:00:00Z"), ("grantee", at "2026-11-04T09:00:00Z")]
              }
          result = decide settings facts
       in do
            gateLevel result `shouldBe` GatePass
            "after the delivery report's last change on 2026-11-04" `T.isInfixOf` gateSummary result `shouldBe` True
            "does not judge what the comment says" `T.isInfixOf` gateSummary result `shouldBe` True

    it "flags when someone else set the endorsed status and no champion commented" $ do
      let facts =
            factsWith
              { champBoard =
                  Right
                    readableBoard
                      { viewCurrentStatus = Just "Ready for Vote"
                      , viewStatusChanges = [move "2026-11-01T10:00:00Z" "Ready for Vote" "someone-else"]
                      }
              }
          result = decide settings facts
       in do
            gateLevel result `shouldBe` GateFlag
            "someone-else moved the milestone to Ready for Vote on 2026-11-01. The champion is champion." `T.isInfixOf` gateSummary result `shouldBe` True
            "No champion has commented on the delivery since the report's last change." `T.isInfixOf` gateSummary result `shouldBe` True

    it "names the champion after a move whose account the board does not give, and does not say that someone else made it" $ do
      let facts = factsWith{champBoard = Right readableBoard{viewCurrentStatus = Just "Ready for Vote", viewStatusChanges = [unnamedMove]}}
       in gateSummary (decide settings facts)
            `shouldBe` "The board shows Ready for Vote. Someone the bot cannot name moved the milestone to Ready for Vote on 2026-11-01. The champion is champion. No champion has commented on the delivery since the report's last change."

    it "passes when a champion moved it on after a move whose account the board does not give" $ do
      let onward = move "2026-11-04T10:00:00Z" "Milestone Approved" "champion"
          facts = factsWith{champBoard = Right readableBoard{viewCurrentStatus = Just "Milestone Approved", viewStatusChanges = [onward, unnamedMove]}}
       in gateLevel (decide settings facts) `shouldBe` GatePass

    it "passes on a champion's comment even when someone else moved the milestone" $ do
      let facts =
            factsWith
              { champBoard =
                  Right
                    readableBoard
                      { viewCurrentStatus = Just "Ready for Vote"
                      , viewStatusChanges = [move "2026-11-01T10:00:00Z" "Ready for Vote" "someone-else"]
                      }
              , champComments = [("champion", at "2026-11-05T09:00:00Z")]
              }
       in gateLevel (decide settings facts) `shouldBe` GatePass

    it "credits the champion's move when staff later moved the milestone on" $ do
      let facts =
            factsWith
              { champBoard =
                  Right
                    readableBoard
                      { viewCurrentStatus = Just "Milestone Approved"
                      , viewStatusChanges =
                          [ move "2026-11-09T10:00:00Z" "Milestone Approved" "staff"
                          , move "2026-11-01T10:00:00Z" "Ready for Vote" "champion"
                          ]
                      }
              }
       in gateLevel (decide settings facts) `shouldBe` GatePass

    it "is unknown when no champion is known, and says so" $ do
      let result = decide settings factsWith{champChampions = []}
       in do
            gateLevel result `shouldBe` GateUnknown
            gateSummary result `shouldBe` "The bot could not tell which account is the champion's."

    it "is unknown when there is no delivery report and no board move, and says which Status the board shows, or that it shows none" $ do
      let results =
            [ decide settings factsWith{champLatestReport = Nothing, champBoard = Right readableBoard{viewCurrentStatus = current}}
            | current <- [Just "In Progress", Nothing]
            ]
          noReport = "No delivery report was found, so the bot cannot compare the champion's comments with it. "
       in do
            map gateLevel results `shouldBe` [GateUnknown, GateUnknown]
            map gateSummary results `shouldBe` [noReport <> "The board shows In Progress.", noReport <> "The milestone has no status on the board."]

    it "is unknown without a report when the board could not be read" $ do
      let result = decide settings factsWith{champLatestReport = Nothing, champBoard = unreadableBoard}
       in do
            gateLevel result `shouldBe` GateUnknown
            "No delivery report was found" `T.isInfixOf` gateSummary result `shouldBe` True
            "no Projects read access" `T.isInfixOf` gateSummary result `shouldBe` True

    it "flags with a report and no champion comment when the board could not be read" $ do
      let result =
            decide
              settings
              factsWith
                { champBoard = unreadableBoard
                , champComments = [("grantee", at "2026-11-05T09:00:00Z")]
                }
       in do
            gateLevel result `shouldBe` GateFlag
            "could not read the board" `T.isInfixOf` gateSummary result `shouldBe` True

    it "says when a champion is in the grantee set" $ do
      let facts =
            factsWith
              { champGrantees = Just ["champion"]
              , champBoard =
                  Right
                    readableBoard
                      { viewCurrentStatus = Just "Ready for Vote"
                      , viewStatusChanges = [move "2026-11-01T10:00:00Z" "Ready for Vote" "champion"]
                      }
              }
       in "champion is also in the grantee set" `T.isInfixOf` gateSummary (decide settings facts) `shouldBe` True

    it "flags with no sign of the champion at all" $ do
      let result = decide settings factsWith
       in do
            gateLevel result `shouldBe` GateFlag
            "No sign that the champion (champion) reviewed the delivery report since its last change on 2026-11-04." `T.isInfixOf` gateSummary result `shouldBe` True

  describe "commentSigns" $
    it "takes the comments of people that are more than a command, by whom and when" $ do
      let posted = at "2026-11-05T09:00:00Z"
          comment author body =
            Comment{commentId = 1, commentAuthor = author, commentBody = body, commentCreatedAt = posted, commentUpdatedAt = posted, commentUrl = "", commentNodeId = ""}
      commentSigns [comment "some-app[bot]" "The evidence holds.", comment "champion" "/verify", comment "grantee" "The evidence holds."]
        `shouldBe` [("grantee", posted)]

  describe "onlyCommand" $
    it "holds for a command alone or with logins after it, and not for a mark on the bot's report, a comment that says more or an empty one" $ do
      map onlyCommand ["/verify", "/verify @acme-dev\r\n", "/vote"] `shouldBe` [True, True, True]
      map onlyCommand ["/wrong A2 The log is linked in the report.", "/verify\n\nThe evidence holds.", "The evidence holds.", ""] `shouldBe` replicate 4 False

  describe "entryMove" $ do
    let columns = ["Ready for Vote", "Milestone Approved"]
        entered = move "2026-11-01T10:00:00Z" "Ready for Vote" "champion"
        onward = move "2026-11-09T10:00:00Z" "Milestone Approved" "staff"
        back = move "2026-11-10T10:00:00Z" "In Progress" "staff"

    it "finds the move that began the current stay" $
      entryMove columns [onward, entered] `shouldBe` Just entered

    it "finds nothing when the milestone has left the columns again" $
      entryMove columns [back, onward, entered] `shouldBe` Nothing

  describe "stayMoves" $ do
    let columns = ["Ready for Vote", "Milestone Approved"]
        before = move "2026-10-01T10:00:00Z" "In Progress" "grantee"
        entered = move "2026-11-01T10:00:00Z" "Ready for Vote" "grantee"
        onward = move "2026-11-09T10:00:00Z" "Milestone Approved" "staff"
        left = move "2026-11-10T10:00:00Z" "In Progress" "staff"

    it "gives the moves of the current stay, oldest first" $
      stayMoves columns [onward, entered, before] `shouldBe` [entered, onward]

    it "gives nothing when the milestone has left the columns again" $
      stayMoves columns [left, onward, entered] `shouldBe` []

-- The settings, the facts and their pieces ------------------------------

settings :: ChampionSettings
settings =
  ChampionSettings
    { champEndorsedStatus = "Ready for Vote"
    , champLaterStatuses = ["Milestone Approved", "Payment under way", "Done"]
    }

-- A report on 2026-11-04, one champion, one comment by someone else.
factsWith :: ChampionFacts
factsWith =
  ChampionFacts
    { champChampions = ["champion"]
    , champBoard = Right readableBoard
    , champLatestReport = Just (at "2026-11-04T09:00:00Z")
    , champComments = [("grantee", at "2026-11-03T09:00:00Z")]
    , champGrantees = Just []
    }

-- | What the board read gives for a milestone in progress that no one moved.
readableBoard :: BoardView
readableBoard =
  BoardView
    { viewIssueOpen = True
    , viewMilestoneIssue = True
    , viewOnBoard = True
    , viewArchived = False
    , viewCurrentStatus = Just "In Progress"
    , viewStatusChanges = []
    , viewReportChangedAt = Nothing
    }

-- | What the board read gives for a token without Projects read access.
unreadableBoard :: BoardRead
unreadableBoard = Left "the token cannot read the board (no Projects read access)"

-- | A change of the board Status at this time, to this column, by this
-- account.
move :: Text -> Text -> Text -> StatusChange
move at_ to by =
  StatusChange{statusChangeAt = at at_, statusChangeBy = Just by, statusChangeByBot = False, statusChangeAutomated = False, statusChangeTo = to}

-- | A move into the endorsed column whose account the board does not give.
unnamedMove :: StatusChange
unnamedMove = (move "2026-11-01T10:00:00Z" "Ready for Vote" ""){statusChangeBy = Nothing}

at :: Text -> UTCTime
at stamp = parseTimeOrError True defaultTimeLocale "%FT%TZ" (T.unpack stamp)
