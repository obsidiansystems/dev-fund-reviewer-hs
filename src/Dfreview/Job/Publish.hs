-- | The publish job as a dry run: check @final.json@ against the posting
-- policy once more, the way the writer does, and list the writes it would
-- make without making them. The writes are the bot comment, at most one
-- cc comment, a reaction on the comment that started the run, and the one
-- Status write the board allows.
module Dfreview.Job.Publish (publishDryRun) where

import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Artifact (Name (..))
import Dfreview.Config (BoardConfig (..), loadBoardConfig)
import Dfreview.Job.Env (Env (..), readInput, writeResult)
import Dfreview.Post.Policy (checkPublish)
import Dfreview.Types.Artifacts
  ( BoardOutcome (..)
  , CommentWrite (..)
  , FinalArtifact (..)
  , PublishRecord (publishIssue, publishRun, publishWrites, publishBoard, publishError)
  , Reaction (..)
  , StartArtifact (..)
  )
import Dfreview.Types.Artifacts qualified as A

-- | The dry run of a publish: the writes listed, or the policy problem
-- that stops them. @publish.json@ is written either way, since the record
-- of a run is written whatever happened in it.
publishDryRun :: Env -> IO PublishRecord
publishDryRun env = do
  start <- readInput env Start
  final <- readInput env Final
  board <- loadBoardConfig (envRoot env)
  case checkPublish (startIssue start) (finalAllowTags final) (commentWriteBody (finalComment final)) (finalCc final) of
    [] -> do
      let record =
            A.PublishRecord
              { publishIssue = finalIssue final
              , publishRun = finalRun final
              , A.publishDryRun = True
              , publishWrites = writesOf final
              , publishBoard = boardWords board final
              , publishError = Nothing
              }
      _ <- writeResult env Publish record
      pure record
    problems -> do
      let record =
            A.PublishRecord
              { publishIssue = finalIssue final
              , publishRun = finalRun final
              , A.publishDryRun = True
              , publishWrites = []
              , publishBoard = "the board is left as it is: the comment breaks the posting policy"
              , publishError = Just (T.intercalate "; " problems)
              }
      _ <- writeResult env Publish record
      pure record

-- | The writes the writer would make, in plain sentences. The bot comment
-- is edited when the start posted one, else a new comment is posted, so
-- the issue never gets two. A measurement writes nothing.
writesOf :: FinalArtifact -> [Text]
writesOf final
  | not (finalPost final) = []
  | otherwise =
      commentWrite
        <> maybeToList (ccWrite <$> finalCc final)
        <> maybeToList (reactionWrite <$> finalReaction final)
  where
    commentWrite = case commentWriteId (finalComment final) of
      Just _ -> ["edit the bot comment"]
      Nothing -> ["post the bot comment"]
    ccWrite cc =
      "post the cc comment, which tags "
        <> T.intercalate ", " (map ("@" <>) (tagLogins cc))
    reactionWrite reaction =
      "add the reaction " <> reactionContent reaction <> " to the comment that started the run"
    tagLogins cc = case T.words (firstLine cc) of
      ("cc" : rest) -> map (T.drop 1) rest
      _ -> []
    firstLine = T.takeWhile (/= '\n')

-- | What the write would make of the board Status, in words: the target
-- column the config names for the run's outcome, when the run moves one.
boardWords :: BoardConfig -> FinalArtifact -> Text
boardWords board final = case finalBoard final >>= targetName of
  Just name -> "would set the Status to " <> name <> ", if the board allows it"
  Nothing -> "the board is left as it is"
  where
    targetName outcome = Map.lookup (outcomeKey outcome) (boardTargets board)

-- | The outcome's name in @config/board.json@.
outcomeKey :: BoardOutcome -> Text
outcomeKey outcome = case outcome of
  EvidenceIncomplete -> "evidence-incomplete"
  ReviewPosted -> "review-posted"
