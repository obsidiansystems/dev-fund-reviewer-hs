-- | The first lines that are commands of the bot: @/wrong \\<id\\> [reason]@
-- and @/verify [\@login ...]@.
--
-- The readers are pure and read only the first line, so that the routing can
-- act on a command before it reads the issue.
module Dfreview.Trigger.Commands
  ( isMarkLine
  , markLine
  , isVerifyLine
  , verifyNamed
  ) where

import Data.Char (isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allMatches, captures, matches, regexI)
import Dfreview.Trigger.Decision (Mark (..))
import Dfreview.Trigger.Facts (Who (..))
import Dfreview.Types.People (Capacity (..))

-- | A mark's first line, the writer's copy of the prototype's pattern. The
-- id is a posted line's six hex characters, in any case, or a criterion
-- label such as @A2@.
wrongRegex :: Regex
wrongRegex = regexI "^/wrong\\s+[#`]*([0-9a-f]{6}|[ad][1-9][0-9]{0,2})[`:,.;)]*(?:\\s+(.*))?$"

-- | A start command's first line: @/verify@ or @/verify \@login ...@, the
-- names separated by spaces, tabs or commas.
verifyRegex :: Regex
verifyRegex = regexI "^/verify((?:[ \t,]+@[A-Za-z0-9](?:[A-Za-z0-9]|-(?=[A-Za-z0-9])){0,38})*)[ \t,]*$"

-- | One @\@login@ inside the names of a @/verify@.
mentionRegex :: Regex
mentionRegex = regexI "@([A-Za-z0-9](?:[A-Za-z0-9]|-(?=[A-Za-z0-9])){0,38})"

-- | A body's first line, with its line ending.
firstLine :: Text -> Text
firstLine = T.takeWhile (\c -> c /= '\n' && c /= '\r')

-- | Whether a first line is a @/wrong@ mark.
isMarkLine :: Text -> Bool
isMarkLine = matches wrongRegex . firstLine

-- | The mark a first line names: the id in lower case when it is a line id,
-- in upper case when it is a criterion label, and the mark counts when a
-- listed reviewer outside the teams made it.
markLine :: Who -> Text -> Text -> Maybe Mark
markLine who by body = do
  groups <- captures wrongRegex (firstLine body)
  (raw, _) <- case groups of
    (raw : rest) -> Just (raw, rest)
    [] -> Nothing
  Just
    Mark
      { markId = markIdOf raw
      , markBy = by
      , markCounts = whoCapacity who by == AsReviewer && not (whoTeamStaff who by)
      }

markIdOf :: Text -> Text
markIdOf raw
  | T.length raw == 6 && T.all isHexDigit raw = T.toLower raw
  | otherwise = T.toUpper raw

-- | Whether a first line is a @/verify@ command at all, with or without
-- names: the route reads it before the issue, so a reviewer's command
-- starts the reads on any issue that is not excluded.
isVerifyLine :: Text -> Bool
isVerifyLine = matches verifyRegex . firstLine

-- | The logins a @/verify@ first line names, in its order. A bare @/verify@
-- names none.
verifyNamed :: Text -> Maybe [Text]
verifyNamed body = do
  groups <- captures verifyRegex (firstLine body)
  case groups of
    (names : _) -> Just [T.drop 1 name | name <- allMatches mentionRegex names]
    [] -> Nothing
