-- | The writer: the only program that runs where the GitHub App's token is.
-- It calls no model. Each command reads an artifact by the digest its job
-- gave, re-checks what it is about to post, and only then makes its fixed
-- calls. What it read of the bot comment decides whether a later run has
-- written there since.
module Dfreview.Write.Main
  ( writeStart
  , writePublish
  , writeAck
  ) where

import Control.Exception (SomeException, displayException)
import Control.Monad (unless, when)
import Control.Monad.Catch (try, throwM, MonadCatch)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Writer (MonadWriter, tell, runWriterT)
import Data.Aeson (FromJSON)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Artifact (Digests, Name (..), digestsFromEnv, fileName, inGitHubActions, readArtifact, writeArtifact)
import Dfreview.Board (BoardDecision (..), BoardView (..), decideStatus, describeReason)
import Dfreview.Board.GitHub (readBoard, setStatus)
import Dfreview.Config (BoardConfig (..), findRoot, loadBoardConfig)
import Dfreview.GitHub (Comment (..), GitHub, describeError, gitHubWithToken, HasGithubRead, HasGithubWrite)
import Dfreview.Marks.Command (parseMark)
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.State (findBotComment, readState)
import Dfreview.Types.Run (BotInfo (..), Mode (..), RunInfo (..))
import Dfreview.Types.State (BotState)
import Dfreview.Types.Writes (BoardOutcome, CommentWrite (..), FinalArtifact (..), PublishRecord (..), Reaction (..), StartArtifact (..))
import Dfreview.Write.Check (checkCc, checkComment, firstLine, markerFirst, movedOn)
import Dfreview.Write.GitHub (comment, comments, createComment, editComment, react)
import System.Environment (lookupEnv)

-- | The board config of this checkout, and the repository the writer may write on.
writerConfig :: IO BoardConfig
writerConfig = findRoot >>= loadBoardConfig

-- | Refuse anything but the Fund's repository: the token reaches others.
-- TODO: Remove, this is nonsense. - jon
ensureRepository :: BoardConfig -> IO ()
ensureRepository config = do
  repository <- liftIO $ lookupEnv "GITHUB_REPOSITORY"
  let wanted = T.toLower (boardRepository config)
  case repository of
    Just given | T.toLower (T.pack given) == wanted -> pure ()
    _ -> fail ("the writer writes only on " <> T.unpack (boardRepository config) <> "; GITHUB_REPOSITORY is not that repository")

-- | The App's login: its slug plus @[bot]@.
botFromEnvironment :: IO Text
botFromEnvironment = do
  slugEnv <- liftIO $ lookupEnv "DFREVIEW_APP_SLUG"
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

-- | The bot comment to write: a given id is used only when it is the App's
-- comment with the marker on this issue; without one, the oldest such
-- comment; 'Nothing' when the issue has none, so a comment is posted.
resolveBotComment :: forall m. (Monad m, MonadFail m, HasGithubRead m) => GitHub -> Text -> Int -> Maybe Int -> m (Maybe Comment)
resolveBotComment gh bot issue given = case given of
  Just ident -> do
    answer <- comment gh ident
    found <- either (fail . T.unpack . describeError) pure answer
    unless (botOwns bot found && commentIsOn issue found) $
      fail ("comment " <> show ident <> " is not the bot comment on this issue; nothing was written")
    pure (Just found)
  Nothing -> do
    answer <- comments gh issue
    found <- either (fail . T.unpack . describeError) pure answer
    pure (findBotComment bot found)

botOwns :: Text -> Comment -> Bool
botOwns bot found = T.toLower (commentAuthor found) == T.toLower bot && markerFirst (commentBody found)

commentIsOn :: Int -> Comment -> Bool
commentIsOn issue found = ("/issues/" <> T.pack (show issue) <> "#issuecomment-") `T.isInfixOf` commentUrl found

-- | Refuse when a later run has written to the bot comment since this run started.
stillOurs :: Int -> StartArtifact -> Maybe Comment -> IO ()
stillOurs issue start target = case target >>= readState issue . commentBody of
  Nothing -> pure ()
  Just (live :: BotState) ->
    when (movedOn live start) $
      fail "the bot comment has moved on since this run started, so nothing was written"

-- | Check the start artifact against this App and, in Actions, this run.
ensureStart :: Text -> StartArtifact -> IO ()
ensureStart bot start = do
  unless (T.toLower (botLogin (startBot start)) == T.toLower bot) $
    fail ("start.json is for the App " <> T.unpack (botLogin (startBot start)) <> ", not " <> T.unpack bot)
  actions <- inGitHubActions
  when actions $ do
    run <- liftIO $ lookupEnv "GITHUB_RUN_ID"
    unless (run == Just (show (runId (startRun start)))) $
      fail ("start.json is of run " <> show (runId (startRun start)) <> ", not of this run")

-- | Post or edit the start's status comment and add the reaction to the
-- comment that started the run. Returns one line per write.
writeStart :: forall m. (Monad m, MonadFail m, HasGithubRead m, HasGithubWrite m, MonadIO m) => GitHub -> FilePath -> m [Text]
writeStart gh dir = do
  config <- liftIO $ writerConfig
  liftIO $ ensureRepository config
  bot <- liftIO $ botFromEnvironment
  digests <- liftIO $ digestsFromEnv
  start <- liftIO $ readByDigest digests dir Start
  liftIO $ ensureStart bot start
  when (runMode (startRun start) == Measure && (isJust (startComment start) || isJust (startReaction start))) $
    fail "start.json of a measurement asks for a write, and a measurement writes nothing"
  commentWrites <- case startComment start of
    Nothing -> pure []
    Just body -> do
      checkOrFail "start.json" (checkComment (commentWriteBody body))
      target <- resolveBotComment gh bot (startIssue start) (commentWriteId body)
      liftIO $ stillOurs (startIssue start) start target
      written <- putComment gh (startIssue start) (commentId <$> target) (commentWriteBody body) "the bot comment with the status line"
      pure [written]
  reactionWrites <- case startReaction start of
    Nothing -> pure []
    Just reaction -> do
      ensureReaction start reaction
      addReaction gh (startIssue start) reaction "the comment that started the run"
  pure (commentWrites <> reactionWrites)

-- | Write what @final.json@ holds, or @start.json@'s body for a failed run
-- when verify did not finish. Always writes @publish.json@.
writePublish :: forall m. (Monad m, MonadFail m, MonadCatch m, HasGithubRead m, HasGithubWrite m, MonadIO m) => GitHub -> FilePath -> m PublishRecord
writePublish gh dir = do
  config <- liftIO $ writerConfig
  liftIO $ ensureRepository config
  bot <- liftIO $ botFromEnvironment
  digests <- liftIO $ digestsFromEnv
  start <- liftIO $ readByDigest digests dir Start
  liftIO $ ensureStart bot start
  (outcome, writes) <- runWriterT $ try $ publishBody gh config bot start dir digests -- odd choice of calling convention and causes type loss. FIXME.
  let record = case outcome of
        Right (_, boardText) -> publishRecord start writes boardText Nothing
        Left (err :: SomeException) -> publishRecord start writes "" (Just (T.pack (displayException err)))
  _ <- liftIO $ writeArtifact dir Publish record
  case outcome of
    Left err -> liftIO $ throwM err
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

publishBody :: forall m. (Monad m, MonadIO m, MonadFail m, HasGithubRead m, HasGithubWrite m, MonadWriter [Text] m) => GitHub -> BoardConfig -> Text -> StartArtifact -> FilePath -> Digests -> m ([Text], Text)
publishBody gh config bot start dir digests = do
  finalDigest <- liftIO $ lookupEnv "DFREVIEW_DIGEST_FINAL"
  case finalDigest of
    Just digest | not (null digest) -> publishFinal gh config bot start dir digests
    _ -> publishFailure gh bot start

publishFinal :: forall m. (Monad m, MonadIO m, MonadFail m, HasGithubRead m, HasGithubWrite m, MonadWriter [Text] m) => GitHub -> BoardConfig -> Text -> StartArtifact -> FilePath -> Digests -> m ([Text], Text)
publishFinal gh config bot start dir digests = do
  final <- liftIO $ readByDigest digests dir Final
  unless (finalIssue final == startIssue start && finalRun final == runId (startRun start)) $
    fail "final.json is not of this run"
  unless (commentWriteId (finalComment final) == (commentWriteId =<< startComment start)) $
    fail "final.json names another bot comment than start.json"
  if not (finalPost final)
    then pure ([], "A measurement leaves the board as it is.")
    else do
      when (runMode (startRun start) == Measure) $
        fail "final.json of a measurement asks to post, and a measurement writes nothing"
      checkOrFail "final.json" (checkComment (commentWriteBody (finalComment final)))
      let ccToWrite = case finalCc final of
            Just cc | not (null (finalAllowTags final)) -> Just cc
            _ -> Nothing
      case ccToWrite of
        Nothing -> pure ()
        Just cc -> checkOrFail "the cc comment" (checkCc (finalAllowTags final) cc)
      case finalBoard final of
        Nothing -> pure ()
        Just _ -> do
          token <- liftIO $ lookupEnv "DFREVIEW_BOARD_TOKEN"
          when (maybe True null token) $
            fail "the run asks for a Status, and DFREVIEW_BOARD_TOKEN was not given; nothing was written"
      target <- resolveBotComment gh bot (finalIssue final) (commentWriteId (finalComment final))
      liftIO $ stillOurs (finalIssue final) start target
      bodyWrite <- putComment gh (finalIssue final) (commentId <$> target) (commentWriteBody (finalComment final)) "the bot comment"
      tell [bodyWrite]
      ccWrites <- case ccToWrite of
        Nothing -> pure []
        Just cc -> do
          present <- ccAlreadyPresent gh bot (finalIssue final) cc
          if present then pure [] else (: []) <$> putComment gh (finalIssue final) Nothing cc "the cc comment"
      tell ccWrites
      reactionWrites <- case finalReaction final of
        Nothing -> pure []
        Just reaction -> do
          ensureReaction start reaction
          addReaction gh (finalIssue final) reaction "the comment that started the run"
      tell reactionWrites
      boardText <- writeBoard config (finalIssue final) (finalReportChangedAt final) (finalBoard final)
      pure (bodyWrite : ccWrites <> reactionWrites, boardText)

publishFailure :: forall m. (Monad m, MonadIO m, MonadFail m, HasGithubRead m, HasGithubWrite m, MonadWriter [Text] m) => GitHub -> Text -> StartArtifact -> m ([Text], Text)
publishFailure gh bot start = case startOnFailure start of
  Nothing -> pure ([], "The run did not finish, so the board is left as it is.")
  Just body -> do
    when (runMode (startRun start) == Measure) $
      fail "start.json's onFailure is of a measurement, and a measurement writes nothing"
    checkOrFail "start.json's onFailure" (checkComment (commentWriteBody body))
    target <- resolveBotComment gh bot (startIssue start) (commentWriteId body)
    liftIO $ stillOurs (startIssue start) start target
    written <- putComment gh (startIssue start) (commentId <$> target) (commentWriteBody body) "the bot comment, saying the run could not finish"
    tell [written]
    pure ([written], "The run did not finish, so the board is left as it is.")

-- | The board write, with its own token. What it answered is recorded in words.
writeBoard :: forall m. (Monad m, MonadIO m, MonadFail m, HasGithubWrite m, HasGithubRead m) => BoardConfig -> Int -> Maybe UTCTime -> Maybe BoardOutcome -> m Text
writeBoard config issue reportChangedAt outcome = case outcome of
  Nothing -> pure "The run leaves the Status as it is."
  Just wanted -> do
    token <- liftIO $ lookupEnv "DFREVIEW_BOARD_TOKEN"
    case token of
      Nothing -> fail "the run asks for a Status, and DFREVIEW_BOARD_TOKEN was not given"
      Just value -> do
        boardGh <- gitHubWithToken (T.pack value)
        answer <- readBoard boardGh config issue
        case answer of
          Left why -> pure ("The board was not written: " <> why <> ".")
          -- a person's move of the Status stands until the report changes after it
          Right (ids, seen) -> case decideStatus config seen{viewReportChangedAt = reportChangedAt} (Just wanted) of
            Leave reason -> pure ("The Status was left as it is: " <> describeReason reason <> ".")
            SetStatus target -> do
              result <- setStatus boardGh config ids target
              pure $ case result of
                Right () -> "The Status was set to \"" <> target <> "\"."
                Left why -> "The Status was not confirmed: " <> why <> "."

-- | Refuse unless the reaction's comment is the one that started the run.
ensureReaction :: forall m. (Monad m, MonadFail m, HasGithubWrite m) => StartArtifact -> Reaction -> m ()
ensureReaction start reaction =
  unless (runCommentId (startRun start) == Just (reactionComment reaction)) $
    fail ("comment " <> show (reactionComment reaction) <> " is not the comment that started the run; nothing was written")

-- | Post (no id) or edit (an id) the bot comment. Returns the line for the record.
putComment :: forall m. (Monad m, MonadFail m, HasGithubWrite m) => GitHub -> Int -> Maybe Int -> Text -> Text -> m Text
putComment gh issue given body what = do
  answer <- case given of
    Just ident -> editComment gh ident body
    Nothing -> createComment gh issue body
  found <- either (fail . T.unpack . describeError) pure answer
  pure (what <> ": " <> (if isNothing given then "posted" else "edited") <> " comment " <> T.pack (show (commentId found)))

-- | Add a reaction, or say in the record why it was not added. A reaction
-- that fails stops nothing.
addReaction :: forall m. (Monad m, MonadFail m, HasGithubRead m, HasGithubWrite m) => GitHub -> Int -> Reaction -> Text -> m [Text]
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

-- | Whether the cc comment is already on the issue, posted by an earlier attempt.
ccAlreadyPresent :: forall m. (Monad m, MonadFail m, HasGithubRead m) => GitHub -> Text -> Int -> Text -> m Bool
ccAlreadyPresent gh bot issue cc = do
  answer <- comments gh issue
  found <- either (fail . T.unpack . describeError) pure answer
  pure (any (\c -> T.toLower (commentAuthor c) == T.toLower bot && commentBody c == cc) found)

checkOrFail :: forall m. (MonadFail m) => Text -> Either Text () -> m ()
checkOrFail label result = either (fail . T.unpack . ((label <> ": ") <>)) pure result

-- | A +1 on a comment whose first line is a @\/wrong@ mark, a confused
-- reaction on a @\/verify@ that starts no run, and nothing else.
writeAck :: forall m. (Monad m, MonadFail m, HasGithubRead m, HasGithubWrite m) => GitHub -> Int -> m Text
writeAck gh ident = do
  answer <- comment gh ident
  found <- either (fail . T.unpack . describeError) pure answer
  content <-
    if isJust (parseMark (commentBody found))
      then pure "+1"
      else
        if matches verifyPattern (firstLine (commentBody found))
          then pure "confused"
          else fail ("comment " <> show ident <> " is neither a \"/wrong\" mark nor a \"/verify\" command")
  result <- react gh ident content
  either (fail . T.unpack . describeError) pure result
  pure ("added a " <> content <> " reaction to comment " <> T.pack (show ident))

verifyPattern :: Regex
verifyPattern = regex "^/verify(?:[ \\t,]+@[A-Za-z0-9][A-Za-z0-9-]{0,38})*[ \\t,]*$"
