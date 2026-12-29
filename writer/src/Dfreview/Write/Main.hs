-- | The writer: the only program that runs where the GitHub App's token is.
-- It calls no model. A command that writes from an artifact reads it by the
-- digest its job gave; every command re-checks what it is about to write,
-- and only then makes its fixed calls. What it read of the bot comment
-- decides whether a later run has written there since.
module Dfreview.Write.Main
  ( writeStart
  , writePublish
  , writeAck
  , UnlinkedReport (..)
  , writeUnlinked
  , unlinkedWrite
  ) where

import Control.Exception (SomeException, displayException, throwIO, try)
import Control.Monad (forM_, guard, mfilter, unless, when)
import Data.Aeson (FromJSON)
import Data.Either (isLeft)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Artifact (Digests, Name (..), digestsFromEnv, fileName, inGitHubActions, readArtifact, writeArtifact)
import Dfreview.Board (BoardDecision (..), BoardReason (..), BoardView (..), decideStatus, describeReason)
import Dfreview.Board.GitHub (readBoard, readForGates, setStatus)
import Dfreview.Config (BoardConfig (..), findRoot, loadBoardConfig)
import Dfreview.GitHub (Comment (..), GhError (..), GitHub (..), describeError)
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.State (findBotComment, readState)
import Dfreview.Text (showText)
import Dfreview.Trigger.Status (reviewRunning, reviewerOrChampion, statusLineOf, unlinkedLine, withStatusAndState, withStatusLine)
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..))
import Dfreview.Types.State (BotState, emptyState)
import Dfreview.Types.Writes (CommentWrite (..), FinalArtifact (..), PublishRecord (..), Reaction (..), StartArtifact (..), reviewWrite, writeLine)
import Dfreview.Write.Check (ackReaction, checkCc, checkComment, checkLogin, failureTextDue, markerFirst, maxChars, movedOn, postedSince)
import Dfreview.Write.GitHub (comment, comments, createComment, editComment, react)
import System.Environment (lookupEnv)

-- | The board config of this checkout, and the repository the writer may write on.
writerConfig :: IO BoardConfig
writerConfig = findRoot >>= loadBoardConfig

-- | Refuse anything but the Fund's repository: the token reaches others.
ensureRepository :: BoardConfig -> IO ()
ensureRepository config = do
  repository <- lookupEnv "GITHUB_REPOSITORY"
  let wanted = T.toLower (boardRepository config)
  case repository of
    Just given | T.toLower (T.pack given) == wanted -> pure ()
    _ -> fail ("the writer writes only on " <> T.unpack (boardRepository config) <> "; GITHUB_REPOSITORY is not that repository")

-- | The App's login: its slug plus @[bot]@.
botFromEnvironment :: IO Text
botFromEnvironment = do
  slugEnv <- lookupEnv "DFREVIEW_APP_SLUG"
  let slug = maybe "" (T.strip . T.pack) slugEnv
  let bare = fromMaybe slug (T.stripSuffix "[bot]" (T.toLower slug))
      login = bare <> "[bot]"
  unless (matches botLoginPattern login) $
    fail "the bot's login is the GitHub App's slug plus [bot]: set DFREVIEW_APP_SLUG to the slug"
  pure login

botLoginPattern :: Regex
botLoginPattern = regex "^[A-Za-z0-9-]{1,39}\\[bot\\]$"

sha256Pattern :: Regex
sha256Pattern = regex "^[0-9a-f]{64}$"

-- | Read an artifact whose bytes must have the digest its job gave; the
-- @.sha256@ file beside it is never trusted.
readByDigest :: FromJSON a => Digests -> FilePath -> Name -> IO a
readByDigest digests dir name = case Map.lookup name digests of
  Just digest | matches sha256Pattern digest -> readArtifact digests dir name
  _ -> fail ("no sha256 was given for " <> fileName name <> ": pass the producing job's output")

-- | The issue's comments; the writer stops when GitHub does not give them.
readComments :: GitHub -> Int -> IO [Comment]
readComments gh issue = do
  answer <- comments gh issue
  either (fail . T.unpack . describeError) pure answer

-- | The bot comment to write: a given id is used only when it is the App's
-- comment with the marker on this issue; without one, or when that comment
-- was deleted since the run started, the oldest such comment; 'Nothing' when
-- the issue has none, so a comment is posted.
resolveBotComment :: GitHub -> Text -> Int -> Maybe Int -> IO (Maybe Comment)
resolveBotComment gh bot issue = \case
  Nothing -> findBotComment bot <$> readComments gh issue
  Just ident ->
    comment gh ident >>= \case
      Left GhNotFound -> resolveBotComment gh bot issue Nothing
      Left err -> fail (T.unpack (describeError err))
      Right found
        | botOwns bot found && commentIsOn issue found -> pure (Just found)
        | otherwise -> fail ("comment " <> show ident <> " is not the bot comment on this issue; nothing was written")

botOwns :: Text -> Comment -> Bool
botOwns bot found = sameLogin (commentAuthor found) bot && markerFirst (commentBody found)

commentIsOn :: Int -> Comment -> Bool
commentIsOn issue found = ("/issues/" <> showText issue <> "#issuecomment-") `T.isInfixOf` commentUrl found

-- | The state the bot comment holds, when there is a comment and its state can be read.
liveState :: Int -> Maybe Comment -> Maybe BotState
liveState issue target = target >>= readState issue . commentBody

-- | Refuse when a later run has written to the bot comment since this run started.
stillOurs :: Int -> StartArtifact -> Maybe Comment -> IO ()
stillOurs issue start target = case liveState issue target of
  Nothing -> pure ()
  Just (live :: BotState) ->
    when (movedOn live start) $
      fail "the bot comment has moved on since this run started, so nothing was written"

-- | Whether two logins are the same account: GitHub ignores case.
sameLogin :: Text -> Text -> Bool
sameLogin a b = T.toLower a == T.toLower b

-- | Whether the run is a measurement, which writes nothing.
measurement :: StartArtifact -> Bool
measurement start = runMode (startRun start) == Measure

-- | Check the start artifact against this App and, in Actions, this run.
ensureStart :: Text -> StartArtifact -> IO ()
ensureStart bot start = do
  unless (sameLogin (botLogin (startBot start)) bot) $
    fail ("start.json is for the App " <> T.unpack (botLogin (startBot start)) <> ", not " <> T.unpack bot)
  actions <- inGitHubActions
  when actions $ do
    run <- lookupEnv "GITHUB_RUN_ID"
    unless (run == Just (show (runId (startRun start)))) $
      fail ("start.json is of run " <> show (runId (startRun start)) <> ", not of this run")

-- | Post or edit the start's status comment, add the reaction to the
-- comment that started the run, and read the board for the gates. Returns
-- one line for each.
writeStart :: GitHub -> FilePath -> IO [Text]
writeStart gh dir = do
  config <- writerConfig
  ensureRepository config
  bot <- botFromEnvironment
  digests <- digestsFromEnv
  start <- readByDigest digests dir Start
  ensureStart bot start
  when (measurement start && (isJust (startComment start) || isJust (startReaction start))) $
    fail "start.json of a measurement asks for a write, and a measurement writes nothing"
  commentWrites <- case startComment start of
    Nothing -> pure []
    Just body -> do
      checkOrFail "start.json" (checkComment (commentWriteBody body))
      target <- resolveBotComment gh bot (startIssue start) (commentWriteId body)
      stillOurs (startIssue start) start target
      written <- putComment gh (startIssue start) (commentId <$> target) (commentWriteBody body) statusComment
      pure [written]
  reactionWrites <- case startReaction start of
    Nothing -> pure []
    Just reaction -> do
      ensureReaction start reaction
      addReaction gh (startIssue start) reaction "the comment that started the run"
  boardLines <- maybe (pure []) (boardForGates config (startIssue start) dir) =<< withBoardToken gh
  pure (commentWrites <> reactionWrites <> boardLines)

-- | Read the board and write @board.json@ for the gates, whose job has no
-- token that reads it. A read that fails stops nothing: the file then says
-- why, and so does the gate on the champion's endorsement.
boardForGates :: BoardConfig -> Int -> FilePath -> GitHub -> IO [Text]
boardForGates config issue dir boardGh = do
  board <- readForGates boardGh config issue
  _ <- writeArtifact dir Board board
  pure [either ("the board for the gates was not read: " <>) (const "the board was read for the gates") board]

-- | This GitHub with the board's own token, when the job has one.
withBoardToken :: GitHub -> IO (Maybe GitHub)
withBoardToken gh = do
  token <- mfilter (not . null) <$> lookupEnv "DFREVIEW_BOARD_TOKEN"
  pure ((\value -> gh{gitHubToken = Just (T.pack value)}) <$> token)

-- | Write what @final.json@ holds, or @start.json@'s body for a failed run
-- when GitHub refuses the review's comment (and the job then fails) or
-- when verify did not finish. After an error of the cc comment the job goes
-- on to the reaction and the Status, and then fails. It also fails, after
-- every other write, when it could not set the Status. Always writes
-- @publish.json@.
writePublish :: GitHub -> FilePath -> IO PublishRecord
writePublish gh dir = do
  config <- writerConfig
  ensureRepository config
  bot <- botFromEnvironment
  digests <- digestsFromEnv
  start <- readByDigest digests dir Start
  ensureStart bot start
  made <- newIORef []
  outcome <- try (publishBody gh config bot start dir digests (\write -> modifyIORef' made (<> [write])))
  writes <- readIORef made
  let record = case outcome of
        Right (_, boardText) -> publishRecord start writes boardText Nothing
        Left (err :: SomeException) -> publishRecord start writes "" (Just (T.pack (displayException err)))
  _ <- writeArtifact dir Publish record
  case outcome of
    Left err -> throwIO err
    Right _ -> pure record

publishRecord :: StartArtifact -> [Text] -> Text -> Maybe Text -> PublishRecord
publishRecord start writes boardText err =
  PublishRecord
    { publishIssue = startIssue start
    , publishRun = runId (startRun start)
    , publishDryRun = False
    , publishWrites = writes
    , publishBoard = boardText
    , publishError = err
    }

publishBody :: GitHub -> BoardConfig -> Text -> StartArtifact -> FilePath -> Digests -> (Text -> IO ()) -> IO ([Text], Text)
publishBody gh config bot start dir digests record = do
  finalDigest <- lookupEnv "DFREVIEW_DIGEST_FINAL"
  case finalDigest of
    Just digest | not (null digest) -> publishFinal gh config bot start dir digests record
    _ -> publishFailure gh bot start record

publishFinal :: GitHub -> BoardConfig -> Text -> StartArtifact -> FilePath -> Digests -> (Text -> IO ()) -> IO ([Text], Text)
publishFinal gh config bot start dir digests record = do
  final <- readByDigest digests dir Final
  unless (finalIssue final == startIssue start && finalRun final == runId (startRun start)) $
    fail "final.json is not of this run"
  unless (commentWriteId (finalComment final) == (commentWriteId =<< startComment start)) $
    fail "final.json names another bot comment than start.json"
  if not (finalPost final)
    then pure ([], "A measurement leaves the board as it is.")
    else do
      when (measurement start) $
        fail "final.json of a measurement asks to post, and a measurement writes nothing"
      checkOrFail "final.json" (checkComment (commentWriteBody (finalComment final)))
      let ccToWrite = finalCc final <* guard (not (null (finalAllowTags final)))
      forM_ ccToWrite (checkOrFail "the cc comment" . checkCc (finalAllowTags final))
      mapM_ (ensureReaction start) (finalReaction final)
      target <- resolveBotComment gh bot (finalIssue final) (commentWriteId (finalComment final))
      stillOurs (finalIssue final) start target
      answer <- tryComment gh (finalIssue final) (finalComment final){commentWriteId = commentId <$> target} reviewWrite
      bodyWrite <- case answer of
        Right write -> pure write
        Left err -> case failureTextDue err (liveState (finalIssue final) target) start of
          Right () -> publishRefused err (publishFailure gh bot start record)
          Left why -> fail (T.unpack ("the write of the review's comment failed: " <> describeError err <> "; " <> why))
      record bodyWrite
      ccAnswer <- maybe (pure (Right [])) (writeCc gh bot (finalIssue final)) ccToWrite
      -- an error is listed with the writes too, so that a later one does not hide it
      let ccWrites = either (\err -> ["the write of the cc comment failed: " <> describeError err]) id ccAnswer
      mapM_ record ccWrites
      reactionWrites <- case finalReaction final of
        Nothing -> pure []
        Just reaction -> addReaction gh (finalIssue final) reaction "the comment that started the run"
      mapM_ record reactionWrites
      boardText <- writeBoard gh config final
      when (isLeft ccAnswer) $ fail (T.unpack (T.intercalate "; " (ccWrites <> [boardText])))
      pure (bodyWrite : ccWrites <> reactionWrites, boardText)

publishFailure :: GitHub -> Text -> StartArtifact -> (Text -> IO ()) -> IO ([Text], Text)
publishFailure gh bot start record = case startOnFailure start of
  Nothing -> pure ([], "The run did not finish, so the board is left as it is.")
  Just body -> do
    let issue = startIssue start
    when (measurement start) $
      fail "start.json's onFailure is of a measurement, and a measurement writes nothing"
    checkOrFail "start.json's onFailure" (checkComment (commentWriteBody body))
    target <- resolveBotComment gh bot issue (commentWriteId body)
    stillOurs issue start target
    line <- case postedSince (liveState issue target) start of
      Just why -> pure ("the text of a run that could not finish was not written: " <> why)
      Nothing -> putComment gh issue (commentId <$> target) (commentWriteBody body) "the bot comment, saying the run could not finish"
    record line
    pure ([line], "The run did not finish, so the board is left as it is.")

-- | Stop the job after GitHub refused the review's comment, once the text
-- for a run that could not finish is written there instead. The error says
-- what was refused, and what was written or why that write failed too.
publishRefused :: GhError -> IO ([Text], Text) -> IO a
publishRefused err writeFailure = do
  outcome <- try writeFailure
  let instead = case outcome of
        Left (why :: SomeException) -> ["writing that the run could not finish failed too: " <> T.pack (displayException why)]
        Right (written, _) -> written
  fail (T.unpack (T.intercalate "; " (("the review's comment was refused: " <> describeError err) : instead)))

-- | The board write, with its own token. What it answered is recorded in words.
-- It comes last, so that a run that stops here has its review on the issue. A
-- run that asks for a Status stops when that token is missing, the board cannot
-- be read, the issue has no item on it or the write is not confirmed. A Status
-- left as it is for another reason, such as a person's move, stops nothing.
writeBoard :: GitHub -> BoardConfig -> FinalArtifact -> IO Text
writeBoard gh config final = case finalBoard final of
  Nothing -> pure "The run leaves the Status as it is."
  Just wanted -> do
    given <- withBoardToken gh
    case given of
      Nothing -> fail "the run asks for a Status, and DFREVIEW_BOARD_TOKEN was not given"
      Just boardGh -> do
        (ids, seen) <- readBoard boardGh config (finalIssue final) >>= checkOrFail "the board was not written"
        -- a person's move of the Status stands until the report changes after it
        case decideStatus config seen{viewReportChangedAt = finalReportChangedAt final} (Just wanted) of
          Leave NotOnBoard -> fail (T.unpack ("the Status was not set: " <> describeReason NotOnBoard))
          Leave reason -> pure ("The Status was left as it is: " <> describeReason reason <> ".")
          SetStatus target -> do
            setStatus boardGh config ids target >>= checkOrFail "the Status was not confirmed"
            pure ("The Status was set to \"" <> target <> "\".")

-- | Refuse unless the reaction's comment is the one that started the run.
ensureReaction :: StartArtifact -> Reaction -> IO ()
ensureReaction start reaction =
  unless (runCommentId (startRun start) == Just (reactionComment reaction)) $
    fail ("comment " <> show (reactionComment reaction) <> " is not the comment that started the run; nothing was written")

-- | What the line for the record calls the bot comment when its status line
-- is written.
statusComment :: Text
statusComment = "the bot comment with the status line"

-- | Post (no id) or edit (an id) the bot comment. Returns the line for the record.
putComment :: GitHub -> Int -> Maybe Int -> Text -> Text -> IO Text
putComment gh issue given body what = do
  answer <- tryComment gh issue CommentWrite{commentWriteId = given, commentWriteBody = body} what
  either (fail . T.unpack . describeError) pure answer

-- | As 'putComment', but GitHub's error is the answer and does not stop the job.
tryComment :: GitHub -> Int -> CommentWrite -> Text -> IO (Either GhError Text)
tryComment gh issue write what = case commentWriteId write of
  Just ident -> fmap (line "edited") <$> editComment gh ident (commentWriteBody write)
  Nothing -> fmap (line "posted") <$> createComment gh issue (commentWriteBody write)
  where
    line done found = writeLine what (done <> " comment " <> showText (commentId found))

-- | Add a reaction, or say in the record why it was not added. A reaction
-- that fails stops nothing.
addReaction :: GitHub -> Int -> Reaction -> Text -> IO [Text]
addReaction gh issue reaction what = do
  answer <- comment gh (reactionComment reaction)
  case answer of
    Left err -> pure [reactionWords reaction what <> " (not added: " <> describeError err <> ")"]
    Right found
      | not (commentIsOn issue found) -> fail ("comment " <> show (reactionComment reaction) <> " is not on this issue; nothing was written")
      | otherwise -> do
          result <- react gh (reactionComment reaction) (reactionContent reaction)
          pure [reactionWords reaction what <> either (\err -> " (not added: " <> describeError err <> ")") (const "") result]

reactionWords :: Reaction -> Text -> Text
reactionWords reaction what = "a " <> reactionContent reaction <> " reaction on " <> what

-- | Post the cc comment, unless it is already on the issue, posted by an
-- earlier attempt. The answer is the line for the record when it was posted
-- now, or GitHub's error, which does not stop the job.
writeCc :: GitHub -> Text -> Int -> Text -> IO (Either GhError [Text])
writeCc gh bot issue cc = do
  answer <- comments gh issue
  case answer of
    Left err -> pure (Left err)
    Right found
      | any (\c -> sameLogin (commentAuthor c) bot && commentBody c == cc) found -> pure (Right [])
      | otherwise -> fmap (: []) <$> tryComment gh issue CommentWrite{commentWriteId = Nothing, commentWriteBody = cc} "the cc comment"

-- | The value, or an error that gives this label and the reason.
checkOrFail :: Text -> Either Text a -> IO a
checkOrFail label result = either (fail . T.unpack . ((label <> ": ") <>)) pure result

-- | A +1 on a comment whose first line is a @\/wrong@ mark, a confused
-- reaction on a @\/verify@ that starts no run, and nothing else.
writeAck :: GitHub -> Int -> IO Text
writeAck gh ident = do
  answer <- comment gh ident
  found <- either (fail . T.unpack . describeError) pure answer
  content <- case ackReaction (commentBody found) of
    Just reaction -> pure reaction
    Nothing -> fail ("comment " <> show ident <> " is neither a \"/wrong\" mark nor a \"/verify\" command")
  result <- react gh ident content
  either (fail . T.unpack . describeError) pure result
  pure ("added a " <> content <> " reaction to comment " <> showText ident)

-- | A delivery report by an account not linked to the grant, as the events
-- workflow gives it: the issue and the account of its own event, and
-- whether a listed reviewer's @\/verify@ would link the account.
data UnlinkedReport = UnlinkedReport
  { unlinkedIssue :: Int
  , unlinkedLogin :: Text
  , unlinkedLinkable :: Bool
  }

-- | The status line for a delivery report by an account not linked to the
-- grant, written into the bot comment on the issue, or posted with a new
-- bot comment when the issue has none. Of GitHub, the writer reads only the
-- issue's comments.
writeUnlinked :: GitHub -> UnlinkedReport -> IO Text
writeUnlinked gh report = do
  writerConfig >>= ensureRepository
  bot <- botFromEnvironment
  check (checkLogin (unlinkedLogin report))
  found <- readComments gh issue
  case unlinkedWrite bot report found of
    Left why -> pure (why <> ", so nothing was written")
    Right CommentWrite{commentWriteId, commentWriteBody} -> do
      check (checkComment commentWriteBody)
      putComment gh issue commentWriteId commentWriteBody statusComment
  where
    issue = unlinkedIssue report
    check = checkOrFail "the status line"

-- | What the status line for a report by an account not linked to the
-- grant writes, given the issue's comments: the bot comment with the line
-- in place of its status line, or a new bot comment with the issue's empty
-- state and the line. It writes nothing, and says why for the job log,
-- when the bot comment
--
-- * shows the line already, so a second report or an edit by the account
--   writes nothing new;
-- * shows a review running. That review writes the whole comment when it
--   ends, and this write waits for no review, so it could put the comment
--   back as it was read;
-- * has no room for the line, as can be with a posted review, which has no
--   status line to replace. The line never cuts a review.
unlinkedWrite :: Text -> UnlinkedReport -> [Comment] -> Either Text CommentWrite
unlinkedWrite bot report found = case findBotComment bot found of
  Nothing -> Right (CommentWrite Nothing (withStatusAndState (emptyState (unlinkedIssue report)) line ""))
  Just existing -> CommentWrite (Just (commentId existing)) <$> withLine (commentBody existing)
  where
    line = unlinkedLine (unlinkedLogin report) (reviewerOrChampion <$ guard (unlinkedLinkable report))
    withLine body
      | statusLineOf body == line = Left "the bot comment already shows the status line"
      | reviewRunning body = Left "the bot comment shows a review running"
      | T.length written > maxChars = Left "the bot comment has no room for the status line"
      | otherwise = Right written
      where
        written = withStatusLine line body
