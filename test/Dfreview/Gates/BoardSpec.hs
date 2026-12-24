-- | "Dfreview.Gates.Board": what the gate reads from the board, by an answer
-- recorded on a test board; and what it gives for an issue that is only on
-- another board, and why the board could not be read, from answers in the form
-- GitHub gives them. The first of those for 'whyUnread' is GitHub's own, to a
-- token without the scope.
module Dfreview.Gates.BoardSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Dfreview.Board.TestAnswers (fundBoardId, graphql, item, projectData, wholeBoard)
import Dfreview.Config (BoardConfig (..), Root (..), loadBoardConfig)
import Dfreview.Gates.Board (BoardMove (..), BoardRead (..), readBoard, whyUnread)
import Dfreview.Gates.ChampionSpec (move, unreadableBoard)
import Dfreview.GitHub (GhError, GraphqlAnswer (..), readAnswer)
import Dfreview.StandIn (answering, recordedAnswer)
import Test.Hspec

spec :: Spec
spec = do
  config <- runIO (loadBoardConfig (Root "."))
  describe "readBoard" $ do
    it "reads the Status and each change of it" $ do
      answer <- recordedAnswer "board/gate"
      (gh, _) <- answering (const (200, answer))
      readBoard gh config 7
        `shouldReturn` BoardRead
          { boardReadable = True
          , boardProblem = Nothing
          , boardOnBoard = True
          , boardStatus = Just "Ready for evidence"
          , boardMoves =
              [ (move "2026-12-23T12:53:31Z" "" "Ready for evidence" "dev-fund-reviewer"){boardMoveFrom = Nothing}
              , move "2026-12-23T12:55:14Z" "Ready for evidence" "Ready for Vote" "a-reviewer"
              , move "2026-12-23T12:59:03Z" "Ready for Vote" "In Progress" "a-reviewer"
              , move "2026-12-23T16:25:29Z" "In Progress" "Ready for evidence" "dev-fund-reviewer"
              ]
          }

    it "gives no Status and no changes for an issue that is only on another board" $ do
      let project = object ["id" .= fundBoardId, "title" .= boardProjectTitle config]
          change = object ["createdAt" .= ("2026-12-23T12:55:14Z" :: Text), "status" .= ("Ready for Vote" :: Text), "project" .= object ["id" .= ("PVT_other" :: Text)]]
          issue = object ["projectItems" .= object ["nodes" .= [item "PVTI_other" "PVT_other" (Just "Ready for Vote")]], "timelineItems" .= object ["nodes" .= [change]]]
      (gh, _) <- answering (const (200, graphql (object ["organization" .= object ["projectV2" .= project], "repository" .= object ["issue" .= issue]])))
      readBoard gh config 7
        `shouldReturn` BoardRead{boardReadable = True, boardProblem = Nothing, boardOnBoard = False, boardStatus = Nothing, boardMoves = []}

    it "says why when the read fails, the project does not show or has another title, or the issue is not found" $ do
      let reading wanted answer = do
            (gh, _) <- answering (const answer)
            readBoard gh wanted 7
          unread why = unreadableBoard{boardProblem = Just why}
      reading config (500, object []) `shouldReturn` unread "GitHub answered 500"
      reading config (200, graphql (projectData Null)) `shouldReturn` unread "the project is not visible to the token"
      reading config{boardProjectTitle = "Another board"} (200, graphql wholeBoard)
        `shouldReturn` unread "project 5 of canton-foundation is \"Dev Fund Milestones\", not \"Another board\""
      reading config (200, graphql wholeBoard) `shouldReturn` unread "issue #7 was not found on the board's side"

  describe "whyUnread" $ do
    it "says that a token without the scope cannot read the board" $
      reason 200 "{\"errors\": [{\"type\": \"INSUFFICIENT_SCOPES\", \"locations\": [{\"line\": 1, \"column\": 52}], \"message\": \"Your token has not been granted the required scopes to execute this query. The 'projectV2' field requires one of the following scopes: ['read:project'], but your token has only been granted the: ['repo'] scopes. Please modify your token's scopes at: https://github.com/settings/tokens.\"}]}"
        `shouldBe` Just "the token cannot read the board (no Projects read access)"

    it "says the same of an App without the permission" $
      reason 200 "{\"data\": {\"organization\": {\"projectV2\": null}}, \"errors\": [{\"type\": \"FORBIDDEN\", \"path\": [\"organization\", \"projectV2\"], \"message\": \"Resource not accessible by integration\"}]}"
        `shouldBe` Just "the token cannot read the board (no Projects read access)"

    it "gives GitHub's words for a GraphQL error of another type" $
      reason 200 "{\"data\": {\"organization\": {\"projectV2\": null}}, \"errors\": [{\"type\": \"NOT_FOUND\", \"path\": [\"organization\", \"projectV2\"], \"message\": \"Could not resolve to a ProjectV2 with the number 5.\"}]}"
        `shouldBe` Just "the read from GitHub failed: GraphQL: NOT_FOUND: Could not resolve to a ProjectV2 with the number 5"

    it "gives GitHub's words for a refused request" $
      reason 401 "{\"message\": \"Bad credentials\", \"documentation_url\": \"https://docs.github.com/rest\", \"status\": \"401\"}"
        `shouldBe` Just "GitHub answered 401: Bad credentials"

-- | Why the board could not be read, from the status and body of the answer
-- to its query; 'Nothing' for an answer without an error.
reason :: Int -> ByteString -> Maybe Text
reason code body = either (Just . whyUnread) (const Nothing) (readAnswer code body >>= graphqlAnswer :: Either GhError Value)
