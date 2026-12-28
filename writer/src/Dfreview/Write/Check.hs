-- | The checks the writer makes on the text it is about to post, on the bot
-- comment it is about to write over, and on the comment it acknowledges.
-- Nothing here writes: every refusal of a text is a 'Left' in words, and the
-- writer stops before its first call. After an error on the review's
-- comment, 'failureTextDue' says whether the text for a run that could not
-- finish is due instead, or why it is not. What these checks would refuse of
-- the bot comment is left out when it is read ('withoutRefused'), so that a
-- text made from it passes them.
--
-- The writer runs where the App's token is, so it keeps its own small reader
-- for the few things it must not trust: a live mention, a command on a line
-- of its own, and the state line a later run may have written.
module Dfreview.Write.Check
  ( checkComment
  , withoutRefused
  , maxChars
  , checkCc
  , checkLogin
  , movedOn
  , postedSince
  , failureTextDue
  , ackReaction
  , markerFirst
  , liveMentions
  ) where

import Data.Char (isAlphaNum)
import Data.List (find)
import Data.Maybe (isJust, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (commentMarker)
import Dfreview.GitHub (GhError (..))
import Dfreview.Marks.Command (parseMark)
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.Text (firstLine)
import Dfreview.Trigger.Verify (isVerifyLine)
import Dfreview.Types.Run (RunInfo (..))
import Dfreview.Types.State (BotState (..), RunEntry (..))
import Dfreview.Types.Writes (StartArtifact (..))

-- | Whether a comment starts with the bot's marker, so that no other bot
-- reads it as a command.
markerFirst :: Text -> Bool
markerFirst body = firstLine body == commentMarker

-- | The longest comment GitHub takes, in characters. Every comment the
-- writer posts is checked against it.
maxChars :: Int
maxChars = 64_000

-- | The checks of the posting policy on a comment that is not a cc comment:
-- it starts with the marker, its second line is a state line, it fits, it
-- mentions nobody outside code, and no line of it starts a command.
checkComment :: Text -> Either Text ()
checkComment body = do
  if markerFirst body then Right () else Left "the comment does not start with the marker"
  case T.splitOn "\n" body of
    _ : second : _ -> checkStateLine (T.dropWhileEnd (== '\r') second)
    _ -> Left "the comment has no state line under the marker"
  if T.length body <= maxChars
    then Right ()
    else Left ("the comment is " <> T.pack (show (T.length body)) <> " characters, more than GitHub takes")
  case liveMentions body of
    [] -> Right ()
    mentions -> Left ("the comment mentions " <> T.intercalate ", " (map ("@" <>) mentions))
  case find startsCommand (T.splitOn "\n" body) of
    Nothing -> Right ()
    Just _ -> Left "a line of the comment starts with a command"
  where
    checkStateLine line
      | T.isPrefixOf stateLineStart line && " -->" `T.isSuffixOf` line = Right ()
      | otherwise = Left "the second line of the comment is not a state line"

-- | Whether a line starts a command, for this bot or another.
startsCommand :: Text -> Bool
startsCommand line = "/" `T.isPrefixOf` T.stripStart line

-- | A comment without the lines that make 'checkComment' refuse it, which a
-- person can add to the bot's: those that mention somebody outside code, and
-- those that start a command.
withoutRefused :: Text -> Text
withoutRefused body =
  T.intercalate "\n" [line | (line, mentions) <- withMentions body, null mentions, not (startsCommand line)]

-- | How a state line begins. The writer checks the shape only; the state's
-- own reader does the rest where it is read.
stateLineStart :: Text
stateLineStart = "<!-- dfreview:state "

-- | The checks of a cc comment: one line that says @cc @a @b@, one to three
-- logins, each one the verify job allowed, and no mention below it.
checkCc :: [Text] -> Text -> Either Text ()
checkCc allowed body = do
  let (first, rest) = case T.splitOn "\n" body of
        [] -> ("", [])
        line : more -> (T.dropWhileEnd (== '\r') line, more)
      logins = mentionsIn first
      allowedSet = Set.fromList (map T.toLower allowed)
  if not (ccFirstLine first) then Left "the cc comment does not start with \"cc @\"" else Right ()
  if not (null logins) && length logins <= 3
    then Right ()
    else Left ("the cc comment tags " <> T.pack (show (length logins)) <> " people, not one to three")
  case filter (\login -> not (Set.member (T.toLower login) allowedSet)) logins of
    [] -> Right ()
    refused -> Left ("the cc comment tags " <> T.intercalate ", " refused <> ", which the verify job did not allow")
  if any (T.isInfixOf "@") rest
    then Left "the cc comment has an \"@\" past its first line"
    else Right ()
  if T.length body <= maxChars
    then Right ()
    else Left "the cc comment is longer than GitHub takes"

-- | The first line of a cc comment: @cc@ and one to three logins, nothing else.
ccFirstLine :: Text -> Bool
ccFirstLine line = not (null logins) && T.strip line == "cc " <> T.intercalate " " (map ("@" <>) logins)
  where
    logins = mentionsIn line

-- | The check of the account a status line names: a GitHub login, which is
-- at most 39 letters, digits and single hyphens, with no hyphen at either
-- end, and nothing else. The line then holds no Markdown, mention or line
-- break the account chose.
checkLogin :: Text -> Either Text ()
checkLogin login
  | matches loginPattern login = Right ()
  | otherwise = Left "the account is not a GitHub login"

loginPattern :: Regex
loginPattern = regex "\\A(?=[A-Za-z0-9-]{1,39}\\z)[A-Za-z0-9](?:-?[A-Za-z0-9])*\\z"

-- | Whether the bot comment has moved on since this run's start. The live
-- state names a run newer than this one that the start did not know: another
-- run wrote here, so this run must not overwrite it.
movedOn :: BotState -> StartArtifact -> Bool
movedOn live start = any newer liveRuns
  where
    thisRun = runId (startRun start)
    known :: Set Int
    known = Set.fromList (thisRun : map entryRun (stateRuns (startState start)))
    liveRuns = maybeToList (stateLastRun live) <> map entryRun (stateRuns live)
    newer run = run > thisRun && not (Set.member run known)

-- | Why the text for a run that could not finish must not be written over a
-- bot comment with this state: it shows a review the start did not know,
-- which is this run's own when GitHub runs some of its jobs again.
postedSince :: Maybe BotState -> StartArtifact -> Maybe Text
postedSince live start
  | isJust shown && shown /= stateLastRun (startState start) =
      Just "the bot comment shows a review posted since this run started, so nothing was written over it"
  | otherwise = Nothing
  where
    -- the run whose review the comment shows
    shown = live >>= stateLastRun

-- | Whether the text for a run that could not finish is due in the bot
-- comment after this error on the review's comment, or why it is not. It is
-- due when GitHub refused the write, with an answer below 500, unless
-- 'postedSince' forbids it. It is not due after an error of GitHub's own
-- (5xx) or when its answer could not be read, since the comment may be the
-- review by then.
failureTextDue :: GhError -> Maybe BotState -> StartArtifact -> Either Text ()
failureTextDue err live start
  | not refused = Left "the review may be on the issue all the same, so nothing more was written"
  | otherwise = maybe (Right ()) Left (postedSince live start)
  where
    refused = case err of
      GhNotFound -> True
      GhStatus code _ -> code < 500
      GhFailed _ -> False

-- | The reaction that acknowledges a comment with this body: a +1 for a
-- @\/wrong@ mark, a confused one for a @\/verify@ that starts no run, and
-- none for any other comment.
ackReaction :: Text -> Maybe Text
ackReaction body
  | isJust (parseMark body) = Just "+1"
  | isVerifyLine body = Just "confused"
  | otherwise = Nothing

-- | The logins mentioned by @\@login@ outside inline and fenced code.
liveMentions :: Text -> [Text]
liveMentions = concatMap snd . withMentions

-- | Each line of a comment, with the logins it mentions by @\@login@ outside
-- inline and fenced code.
withMentions :: Text -> [(Text, [Text])]
withMentions = go False . T.splitOn "\n"
  where
    go _ [] = []
    go inside (line : rest)
      | isFence line = (line, []) : go (not inside) rest
      | inside || "<!--" `T.isPrefixOf` T.stripStart line = (line, []) : go inside rest
      | otherwise = (line, mentionsIn line) : go inside rest
    isFence line =
      let stripped = T.dropWhile (== ' ') line
       in T.isPrefixOf "```" stripped || T.isPrefixOf "~~~" stripped

-- | The logins mentioned by @\@login@ outside inline code on one line.
mentionsIn :: Text -> [Text]
mentionsIn line = go (withoutCodeSpans line)
  where
    go text = case T.breakOn "@" text of
      (_, rest) | T.null rest -> []
      (before, rest) ->
        let after = T.drop 1 rest
            (login, rest') = T.span isLoginChar after
            okay = maybe False (isAlphaNum . fst) (T.uncons login) && not (afterLogin before)
         in [login | okay] <> go rest'
    isLoginChar c = isAlphaNum c || c == '-' || c == '_'
    afterLogin before = case T.unsnoc before of
      Nothing -> False
      Just (_, c) -> isLoginChar c || c == '@'

-- | The text with every inline code span blanked out. A run of backticks
-- with no matching run after it is literal text, as CommonMark renders it,
-- so a mention after a stray backtick still counts. A backtick that a
-- backslash escapes opens no span either.
withoutCodeSpans :: Text -> Text
withoutCodeSpans = go
  where
    go text = case T.breakOn "`" text of
      (before, rest)
        | T.null rest -> before
        | escapes before -> before <> "`" <> go (T.drop 1 rest)
        | otherwise ->
            let (ticks, afterTicks) = T.span (== '`') rest
                (_, afterCode) = T.breakOn ticks afterTicks
             in if T.null afterCode
                  then before <> ticks <> go afterTicks
                  else before <> " " <> go (T.drop (T.length ticks) afterCode)
    -- whether a text ends in a backslash that no other one escapes
    escapes = odd . T.length . T.takeWhileEnd (== '\\')
