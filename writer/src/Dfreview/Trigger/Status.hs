-- | The status line of the bot's comment: who started the run, how it came,
-- when, and where the run is, or that a delivery report's author is not
-- linked to the grant.
--
-- The writer posts the line the start prepares, and the line for a report
-- by an account not linked to the grant; nothing else writes it.
module Dfreview.Trigger.Status
  ( statusLine
  , unlinkedLine
  , granteesList
  , reviewerOrChampion
  , whoCanVerify
  , statusLineOf
  , reviewRunning
  , withStatusLine
  , withStatusAndState
  ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (commentMarker)
import Dfreview.State (withState)
import Dfreview.Text (code, minute)
import Dfreview.Types.People (listsFile)
import Dfreview.Types.Run (Mode (..), RunInfo (..), runLink, triggerWords)
import Dfreview.Types.State (BotState)

-- | The status line a run writes into the bot comment, the line after the
-- state line: who started it, how it came, when, and where the run is.
statusLine :: RunInfo -> Text
statusLine run =
  "**Status:** "
    <> what
    <> " started "
    <> who
    <> " at "
    <> minute (runAt run)
    <> ", "
    <> place
    <> "."
  where
    what = case runMode run of
      Measure -> "Measurement run"
      Review -> "Review"
    who = case runStarter run of
      Nothing -> "by the " <> triggerWords (runTrigger run)
      Just login -> "by `" <> login <> "` (" <> triggerWords (runTrigger run) <> ")"
    place = fromMaybe ("run " <> T.pack (show (runId run)) <> ", a local run outside GitHub Actions") (runLink run)

-- | The status line for a delivery report by an account not linked to the
-- grant, with who can link it when a @/verify@ that names the account
-- would, and which list links it to the whole grant. The login and the command
-- are code, so that nobody is tagged.
unlinkedLine :: Text -> Maybe Text -> Text
unlinkedLine login linker = T.unwords (found : foldMap advice linker)
  where
    found = "A delivery report by " <> code login <> " was found. This account is not linked to the grant."
    advice who =
      [ "A " <> who <> " can link it and start the review with " <> code ("/verify @" <> login) <> "."
      , "An entry in " <> granteesList <> " links it for every milestone of the grant whose issue names the merged proposal."
      ]

-- | The Fund's list that links accounts to a grant, by its path, as code.
granteesList :: Text
granteesList = code (T.pack (listsFile False "grantees"))

-- | Who besides the grantee can use @/verify@, without the article, in a
-- text that does not go by the milestone's champions: a refusal, or the
-- status line that the writer posts.
reviewerOrChampion :: Text
reviewerOrChampion = "listed reviewer or the milestone's champion"

-- | The same on a milestone with these champions. With none known it names
-- a listed reviewer alone, as the bot starts nothing for an account that it
-- does not know as the champion.
whoCanVerify :: [Text] -> Text
whoCanVerify champions = if null champions then "listed reviewer" else reviewerOrChampion

-- | The status line the bot comment shows, or empty when the body has none
-- where one stands.
statusLineOf :: Text -> Text
statusLineOf body = case drop 2 (T.lines body) of
  (line : _) | statusPrefix `T.isPrefixOf` line -> T.drop (T.length statusPrefix) line
  _ -> ""

-- | Whether the bot comment shows a review that is running: its status
-- line is the one 'statusLine' writes for a review, which stands until the
-- run posts its review or says that it could not finish.
reviewRunning :: Text -> Bool
reviewRunning body = "Review started " `T.isPrefixOf` statusLineOf body

statusPrefix :: Text
statusPrefix = "**Status:** "

-- | The body with this status line set: the line after the state line when
-- there is one, else the line after the marker. An older status line there
-- is replaced; a body that does not start with the marker gets it first.
-- The state line itself is 'Dfreview.State.withState'.
withStatusLine :: Text -> Text -> Text
withStatusLine status body =
  T.intercalate "\n" (before ++ [rendered] ++ after')
  where
    rendered
      | statusPrefix `T.isPrefixOf` status = status
      | otherwise = statusPrefix <> status
    lines' = ensureMarker (T.lines body)
    (before, after) = splitAt 2 lines'
    ensureMarker (marker : rest) | marker == commentMarker = marker : rest
    ensureMarker rest = commentMarker : rest
    after' = dropStatus after
    dropStatus (line : more) | statusPrefix `T.isPrefixOf` line = more
    dropStatus rest = rest

-- | The bot comment's body with this state line and this status line, and
-- the earlier report under them. A body without the marker gets it.
withStatusAndState :: BotState -> Text -> Text -> Text
withStatusAndState state status body =
  withStatusLine status (withState state (bodyBelowState body))

-- | The body under the marker and the state line, which the builders put
-- back.
bodyBelowState :: Text -> Text
bodyBelowState body = case T.lines body of
  (marker : rest) | marker == commentMarker -> T.intercalate "\n" (dropStateLine rest)
  _ -> body
  where
    dropStateLine (line : more) | statePrefix `T.isPrefixOf` line = more
    dropStateLine rest = rest
    statePrefix = "<!-- dfreview:state "
