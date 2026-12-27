-- | The state line: its round trip, its refusal of a line that was not
-- written the way the bot writes it, and the run limit across a day.
module Dfreview.StateSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeOrError)
import Dfreview.Config (commentMarker)
import Dfreview.GitHub (Comment (..))
import Dfreview.State
import Dfreview.Types.Run (Trigger (..))
import Dfreview.Types.State
import Test.Hspec

at :: Text -> UTCTime
at = parseTimeOrError True defaultTimeLocale "%FT%T%QZ" . T.unpack

chargedRun :: Int -> Text -> Text -> RunEntry
chargedRun run at' by =
  RunEntry
    { entryRun = run
    , entryAt = at at'
    , entryBy = Just by
    , entryVia = ByCommand
    , entryCharged = True
    , entryRefunded = False
    }

-- | A comment on an issue: its id, its author and its body.
comment :: Int -> Text -> Text -> Comment
comment n author body =
  Comment
    { commentId = n
    , commentAuthor = author
    , commentBody = body
    , commentCreatedAt = time
    , commentUpdatedAt = time
    , commentUrl = ""
    , commentNodeId = ""
    }
  where
    time = at "2026-10-28T10:00:00Z"

spec :: Spec
spec = do
  describe "Dfreview.State" $ do
    it "round-trips a state through its line" $ do
      let state = (emptyState 7){stateRuns = [chargedRun 11 "2026-10-28T10:01:00Z" "alice"]}
      case parseStateLine (stateLine state) of
        Nothing -> fail "the line the bot writes is not read back"
        Just state' -> state' `shouldBe` state

    it "refuses a line that holds a raw @, <, >, &, # or /" $ do
      let state = (emptyState 7){stateTagged = ["a@b"]}
      parseStateLine (T.replace "\\u0040" "@" (stateLine state)) `shouldBe` Nothing

    it "refuses a line that is not the state line" $ do
      parseStateLine "<!-- something else -->" `shouldBe` Nothing
      parseStateLine "not a state line at all" `shouldBe` Nothing

    it "builds a comment with the state line under the marker, and reads it back" $ do
      let state = emptyState 7
          body = withState state "The status.\n\nThe lines."
      T.take (T.length commentMarker) body `shouldBe` commentMarker
      readState 7 body `shouldBe` Just state
      readState 8 body `shouldBe` Nothing

    it "replaces the state line of a comment that has one" $ do
      let state = emptyState 7
          again = withState (state{stateLastRun = Just 3}) (withState state "status")
      readState 7 again `shouldBe` Just (state{stateLastRun = Just 3})

    it "finds the oldest comment by the bot that starts with the marker" $ do
      let first = comment 1 "dev-fund-reviewer[bot]" (commentMarker <> "\n<!-- dfreview:state {} -->")
          second = comment 2 "dev-fund-reviewer[bot]" (commentMarker <> "\n<!-- dfreview:state {} -->")
          other = comment 3 "someone-else" (commentMarker <> "\n<!-- dfreview:state {} -->")
          late = comment 4 "dev-fund-reviewer[bot]" "not the marker"
      findBotComment "dev-fund-reviewer[bot]" [other, second, first, late] `shouldBe` Just first
      findBotComment "dev-fund-reviewer[bot]" [other] `shouldBe` Nothing

    it "finds a bot comment whose lines end in CRLF, and gives it back with line feeds alone" $ do
      let body = withState (emptyState 7) "The status."
          edited author = comment 1 author (T.replace "\n" "\r\n" body)
          found = findBotComment "dev-fund-reviewer[bot]" [edited "dev-fund-reviewer[bot]"]
      fmap commentBody found `shouldBe` Just body
      (readState 7 . commentBody =<< found) `shouldBe` Just (emptyState 7)
      findBotComment "dev-fund-reviewer[bot]" [edited "someone-else"] `shouldBe` Nothing

    it "gives a bot comment back without the lines a person added that the writer refuses, also one above the state line" $ do
      let body = withState (emptyState 7) "The review."
          edited = T.replace "\n<!-- dfreview:state" "\n@champ please look\n<!-- dfreview:state" body <> "\n/verify"
      fmap commentBody (findBotComment "dev-fund-reviewer[bot]" [comment 1 "dev-fund-reviewer[bot]" edited]) `shouldBe` Just body

    it "counts the charged runs of the UTC day, a refunded one not" $ do
      let state =
            (emptyState 7)
              { stateRuns =
                  [ chargedRun 1 "2026-10-28T09:00:00Z" "alice"
                  , chargedRun 2 "2026-10-28T23:59:00Z" "alice"
                  , (chargedRun 3 "2026-10-28T12:00:00Z" "alice"){entryRefunded = True}
                  , chargedRun 4 "2026-10-27T23:00:00Z" "alice"
                  , chargedRun 5 "2026-10-29T00:00:01Z" "alice"
                  ]
              }
      chargedToday (at "2026-10-28T23:30:00Z") state `shouldBe` 2

    it "charges a refunded run again when its day and the state's differ" $ do
      let state =
            (emptyState 7)
              { stateRuns = [(chargedRun 1 "2026-10-28T23:59:00Z" "alice"){entryRefunded = True}]
              }
      chargedToday (at "2026-10-29T00:00:01Z") state `shouldBe` 0

    it "records a run, at most 150 of them and none older than 7 days" $ do
      let state = emptyState 7
          runs = [chargedRun n "2026-10-28T10:00:00Z" "alice" | n <- [1 .. 200]]
          recorded = foldl (flip recordRun) state runs
      length (stateRuns recorded) `shouldBe` 150

    it "refunds a run, and then it is not charged" $ do
      let state = recordRun (chargedRun 1 "2026-10-28T10:00:00Z" "alice") (emptyState 7)
      chargedToday (at "2026-10-28T11:00:00Z") state `shouldBe` 1
      let refunded = refundRun 1 state
      chargedToday (at "2026-10-28T11:00:00Z") refunded `shouldBe` 0

    it "marks a refunded run that was not charged too, and no other run" $ do
      let uncharged run = (chargedRun run "2026-10-28T10:00:00Z" "alice"){entryCharged = False}
      map entryRefunded (stateRuns (refundRun 1 (emptyState 7){stateRuns = [uncharged 2, uncharged 1]})) `shouldBe` [False, True]
