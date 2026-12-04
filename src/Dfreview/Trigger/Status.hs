-- | The status line of the bot's comment: who started the run, how it came,
-- when, and where the run is.
--
-- The writer posts the line the start prepares; nothing else writes it.
module Dfreview.Trigger.Status
  ( statusLine
  , statusLineOf
  , withStatusLine
  , withStatusAndState
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (commentMarker)
import Dfreview.State (withState)
import Dfreview.Text (minute)
import Dfreview.Types.Run (Mode (..), RunInfo (..), triggerWords)
import Dfreview.Types.State (BotState)

-- | The status line a run writes into the bot comment, the line after the
-- state line: who started it, how it came, when, and where the run is.
statusLine :: RunInfo -> Maybe Text -> Text
statusLine run url =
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
    place
      | runLocal run = "run " <> runNamedNoLink <> ", a local run outside GitHub Actions"
      | Just url' <- url = "run [" <> runNamedNoLink <> "](" <> url' <> ")"
      | otherwise = "run " <> runNamedNoLink
    runNamedNoLink = T.pack (show (runId run))

-- | The status line the bot comment shows while a review runs, or empty
-- when the body has none where one stands.
statusLineOf :: Text -> Text
statusLineOf body = case drop 2 (T.lines body) of
  (line : _) | statusPrefix `T.isPrefixOf` line -> T.drop (T.length statusPrefix) line
  _ -> ""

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
