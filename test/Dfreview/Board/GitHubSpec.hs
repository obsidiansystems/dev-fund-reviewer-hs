-- | The board's two reads and its one write on a GitHub in memory: which
-- board, field and item a write goes to, which Status change reads as the
-- last, that a name that does not resolve, an issue with no item or two on
-- the board or an answer with errors writes nothing, what the gates get of
-- the reads, and what a write says of the Status it reads back.
module Dfreview.Board.GitHubSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), object, (.=))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Time (TimeOfDay (..), UTCTime (..), fromGregorian, timeOfDayToTime)
import Dfreview.Board (BoardDecision (..), BoardReason (..), BoardView (..), StatusChange (..), decideStatus)
import Dfreview.Board.GitHub (BoardIds (..), readBoard, readForGates, setStatus)
import Dfreview.Board.TestAnswers (board, boardData, boardDataWith, boardItemId, boardWith, bot, columns, fundBoardId, graphql, isStatusWrite, issueData, issueDataWith, item, onBoard, optionId, otherField, person, projectData, statusChange, statusField, statusFieldId, statusWrites, wholeBoard)
import Dfreview.Config (BoardConfig (..), Root (..), loadBoardConfig)
import Dfreview.StandIn (answering, recorded, recordedAnswer)
import Dfreview.Types.Writes (BoardOutcome (..))
import Test.Hspec

spec :: Spec
spec = do
  config <- runIO (loadBoardConfig (Root "."))
  describe "readBoard" $ do
    it "finds the ids of the configured board's Status field and options, and the issue's item on that board, not the one on another" $ do
      (gh, _) <- answering (boardWith [item "PVTI_other" "PVT_other" (Just "Done"), onBoard "In Progress"] [])
      fmap fst <$> readBoard gh config 7 `shouldReturn` Right ids

    it "reads who changed the Status last on the Fund's board, in whatever order the changes come, so that a person's move after the bot's write stands, and one before it does not" $ do
      let decided changes = do
            (gh, _) <- answering (boardWith [onBoard "In Progress"] changes)
            Right (_, view) <- readBoard gh config 7
            pure (decideStatus config view (Just ReviewPosted))
          changed = statusChange fundBoardId
      decided [changed "2026-12-01T10:00:00Z" bot, changed "2026-12-01T11:00:00Z" person, statusChange "PVT_other" "2026-12-01T12:00:00Z" bot] `shouldReturn` Leave SetByPerson
      decided [changed "2026-12-01T10:00:00Z" person, changed "2026-12-01T11:00:00Z" bot] `shouldReturn` SetStatus "Ready for Milestone Review"
      decided [changed "2026-12-01T11:00:00Z" person, changed "2026-12-01T10:00:00Z" bot] `shouldReturn` Leave SetByPerson

    it "reads the answers that GitHub gave about a board like the Fund's: its ids, the item's Status, and each change of it, newest first" $ do
      project <- recordedAnswer "board/project"
      issue <- recordedAnswer "board/item"
      (gh, _) <- answering (board project issue)
      let options =
            [ ("In Progress", "c739d827")
            , ("Ready for evidence", "bd5db4f3")
            , ("Ready for Milestone Review", "6fe2aaac")
            , ("Ready for Vote", "d3fb664d")
            , ("Milestone Approved", "748ff9c3")
            , ("Payment under way", "55a62420")
            , ("Done", "76a7502d")
            ]
          moved by isBot column time =
            StatusChange
              { statusChangeAt = UTCTime (fromGregorian 2026 12 23) (timeOfDayToTime time)
              , statusChangeBy = Just by
              , statusChangeByBot = isBot
              , statusChangeAutomated = False
              , statusChangeTo = column
              }
          view =
            BoardView
              { viewIssueOpen = True
              , viewMilestoneIssue = True
              , viewOnBoard = True
              , viewArchived = False
              , viewCurrentStatus = Just "Ready for evidence"
              , viewStatusChanges =
                  [ moved "dev-fund-reviewer" True "Ready for evidence" (TimeOfDay 16 25 29)
                  , moved "a-reviewer" False "In Progress" (TimeOfDay 12 59 3)
                  , moved "a-reviewer" False "Ready for Vote" (TimeOfDay 12 55 14)
                  , moved "dev-fund-reviewer" True "Ready for evidence" (TimeOfDay 12 53 31)
                  ]
              , viewReportChangedAt = Nothing
              }
      readBoard gh config 7 `shouldReturn` Right (ids{idsOptions = Map.fromList options}, view)

    it "reads no further when the project, its title, its Status field or an option does not resolve, or the project is closed, and says which" $ do
      let reading wanted answer = do
            (gh, calls) <- answering (const (200, graphql answer))
            result <- fmap fst <$> readBoard gh wanted 7
            (result,) . length <$> calls
      reading config (projectData Null) `shouldReturn` (Left "project 5 of canton-foundation was not found", 1)
      reading config{boardProjectTitle = "Another board"} wholeBoard `shouldReturn` (Left "the project is \"Dev Fund Milestones\", not \"Another board\"", 1)
      reading config (boardDataWith ["closed" .= True]) `shouldReturn` (Left "the project is closed", 1)
      forM_ [Null, otherField] $ \field ->
        reading config (boardData field) `shouldReturn` (Left "the project has no single-select field \"Status\"", 1)
      reading config (boardData (statusField (filter (/= "Done") columns))) `shouldReturn` (Left "the field \"Status\" has 0 options named \"Done\"", 1)
      reading config (boardData (statusField ("Done" : columns))) `shouldReturn` (Left "the field \"Status\" has 2 options named \"Done\"", 1)

    it "takes an answer with errors as a read that failed" $ do
      let notFound = object ["type" .= ("NOT_FOUND" :: Text), "message" .= ("Could not resolve to a Repository with the name 'canton-foundation/canton-dev-fund'." :: Text)]
      (gh, _) <- answering (board (graphql wholeBoard) (object ["data" .= object ["repository" .= Null], "errors" .= [notFound]]))
      fmap fst <$> readBoard gh config 7
        `shouldReturn` Left "the read from GitHub failed: GraphQL: NOT_FOUND: Could not resolve to a Repository with the name 'canton-foundation/canton-dev-fund'"

    it "gives no item for an issue that is not on the board, and a write on it sends nothing" $ do
      (gh, calls) <- answering (boardWith [item "PVTI_other" "PVT_other" (Just "In Progress")] [])
      Right (found, _) <- readBoard gh config 7
      idsItem found `shouldBe` Nothing
      setStatus gh config found "Ready for Milestone Review" `shouldReturn` Left "the item or the option is not known, so nothing was written"
      statusWrites <$> calls `shouldReturn` []

    it "refuses an issue with two items on the board, or with an item it could not read and none on the board" $ do
      let reading items = do
            (gh, _) <- answering (boardWith items [])
            fmap fst <$> readBoard gh config 7
      reading [onBoard "In Progress", onBoard "Done"] `shouldReturn` Left "the issue has 2 items on the board"
      reading [Null] `shouldReturn` Left "an item of #7 could not be read, and it may be the one on the project"
      reading [Null, onBoard "In Progress"] `shouldReturn` Right ids

    it "refuses an issue that is in another repository now, and one whose labels or project items GitHub gives only in part" $ do
      let reading given = do
            (gh, _) <- answering (board (graphql wholeBoard) (graphql (issueDataWith given 7 [] [])))
            fmap fst <$> readBoard gh config 7
          inPart = object ["totalCount" .= (101 :: Int), "nodes" .= ([] :: [Value])]
      reading ["repository" .= object ["nameWithOwner" .= ("acme/widget" :: Text)]] `shouldReturn` Left "the issue is in acme/widget"
      reading ["labels" .= inPart] `shouldReturn` Left "the labels of the issue did not fit in one page"
      reading ["projectItems" .= inPart] `shouldReturn` Left "the project items of the issue did not fit in one page"

  describe "readForGates" $ do
    it "gives the view of a board with an item for the issue" $ do
      (gh, _) <- answering (boardWith [onBoard "Ready for Vote"] [])
      fmap viewCurrentStatus <$> readForGates gh config 7 `shouldReturn` Right (Just "Ready for Vote")

    it "takes a board without an item for the issue as not read, whether the issue is on another board or GitHub gives none of its items, as for a public board without Projects access" $
      forM_ [[item "PVTI_other" "PVT_other" (Just "Ready for Vote")], []] $ \items -> do
        (gh, _) <- answering (boardWith items [])
        readForGates gh config 7 `shouldReturn` Left "the board has no item for this issue that the token can see"

    it "says that a token without the scope, or an App without the permission, cannot read the board, whichever of the two reads GitHub refuses" $
      forM_ [withoutScope, withoutPermission] $ \refused ->
        forM_ [const (200, refused), board (graphql wholeBoard) refused] $ \answers -> do
          (gh, _) <- answering answers
          readForGates gh config 7 `shouldReturn` Left "the token cannot read the board (no Projects read access)"

    it "gives GitHub's words for a request that it refuses for another reason" $ do
      (gh, _) <- answering (const (401, object ["message" .= ("Bad credentials" :: Text)]))
      readForGates gh config 7 `shouldReturn` Left "GitHub answered 401: Bad credentials"

  describe "setStatus" $ do
    it "writes the option's id on the board's item and Status field, and takes the write as done when the Status reads back as set" $ do
      (gh, calls) <- answering (boardWith [onBoard "Ready for Milestone Review"] [])
      setStatus gh config ids "Ready for Milestone Review" `shouldReturn` Right ()
      statusWrites <$> calls `shouldReturn` [object ["project" .= idsProject ids, "item" .= idsItem ids, "field" .= idsField ids, "option" .= optionId "Ready for Milestone Review"]]

    it "goes by the read-back whatever GitHub answers the write" $ do
      let setting written readBack = do
            (gh, _) <- answering (\call -> if isStatusWrite call then written else readBack)
            setStatus gh config ids "Ready for Milestone Review"
          accepted = (200, graphql (object []))
          failed = (500, object [])
          showing items = (200, graphql (issueData 7 items []))
      setting failed (showing [onBoard "Ready for Milestone Review"]) `shouldReturn` Right ()
      setting failed (showing [onBoard "In Progress"]) `shouldReturn` Left "the Status reads \"In Progress\" after the write"
      setting failed (showing []) `shouldReturn` Left "GitHub answered 500; the Status does not read back as the target"
      setting accepted (showing [item boardItemId fundBoardId Nothing]) `shouldReturn` Left "the Status reads as no option after the write"
      setting accepted (showing [item "PVTI_other" "PVT_other" (Just "Ready for Milestone Review"), onBoard "In Progress"]) `shouldReturn` Left "the Status reads \"In Progress\" after the write"
      setting accepted failed `shouldReturn` Left "GitHub answered 500"

-- | The ids of a write on issue 7's item on the Fund's board.
ids :: BoardIds
ids =
  BoardIds
    { idsProject = fundBoardId
    , idsField = statusFieldId
    , idsItem = Just boardItemId
    , idsIssue = 7
    , idsOptions = Map.fromList [(name, optionId name) | name <- columns]
    }

-- | What GitHub answered a query for the board to a token without the
-- scope, and the form of its answer to an App without the permission.
withoutScope, withoutPermission :: Value
withoutScope = recorded "{\"errors\": [{\"type\": \"INSUFFICIENT_SCOPES\", \"locations\": [{\"line\": 1, \"column\": 52}], \"message\": \"Your token has not been granted the required scopes to execute this query. The 'projectV2' field requires one of the following scopes: ['read:project'], but your token has only been granted the: ['repo'] scopes. Please modify your token's scopes at: https://github.com/settings/tokens.\"}]}"
withoutPermission = recorded "{\"data\": {\"organization\": {\"projectV2\": null}}, \"errors\": [{\"type\": \"FORBIDDEN\", \"path\": [\"organization\", \"projectV2\"], \"message\": \"Resource not accessible by integration\"}]}"
