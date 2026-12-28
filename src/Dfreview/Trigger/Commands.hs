-- | The first line that is a mark, @/wrong \\<id\\> [reason]@, as the trigger
-- reads it. "Dfreview.Trigger.Verify" reads the @/verify@ command.
--
-- The readers are pure and read only the first line.
module Dfreview.Trigger.Commands
  ( isMarkLine
  , markLine
  ) where

import Data.Char (isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, captures, matches, regexI)
import Dfreview.Text (firstLine)
import Dfreview.Trigger.Decision (Mark (..))
import Dfreview.Trigger.Facts (Who (..))
import Dfreview.Types.People (Capacity (..))

-- | A mark's first line. The id is a posted line's six hex characters, in
-- any case, or a criterion label such as @A2@.
wrongRegex :: Regex
wrongRegex = regexI "^/wrong\\s+[#`]*([0-9a-f]{6}|[ad][1-9][0-9]{0,2})[`:,.;)]*(?:\\s+(.*))?$"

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
