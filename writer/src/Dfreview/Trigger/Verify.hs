-- | The @/verify [\@login ...]@ command, as the first line of a comment gives
-- it. The trigger reads it to start a review, and the writer to acknowledge
-- one that starts none.
module Dfreview.Trigger.Verify
  ( isVerifyLine
  , verifyNamed
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allMatches, captures, matches, regexI)
import Dfreview.Text (firstLine)

-- | A start command's first line: @/verify@ or @/verify \@login ...@, the
-- names separated by spaces, tabs or commas.
verifyRegex :: Regex
verifyRegex = regexI ("^/verify((?:[ \t,]+@" <> loginWord <> ")*)[ \t,]*$")

-- | One @\@login@ inside the names of a @/verify@.
mentionRegex :: Regex
mentionRegex = regexI ("@(" <> loginWord <> ")")

-- | One login of a @/verify@, as a pattern: at most 39 letters, digits and
-- single hyphens, with no hyphen at either end.
loginWord :: Text
loginWord = "[A-Za-z0-9](?:[A-Za-z0-9]|-(?=[A-Za-z0-9])){0,38}"

-- | Whether a first line is a @/verify@ command at all, with or without
-- names.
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
