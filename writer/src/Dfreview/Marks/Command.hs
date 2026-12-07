-- | The @\/wrong@ command as a comment gives it: the line it names and the
-- reason it gives. The first line of the comment is the command; lines that
-- quote an earlier comment are left out of the reason.
module Dfreview.Marks.Command
  ( Mark (..)
  , parseMark
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, captures, regexI)
import Dfreview.Text (cut, linesOf)

-- | One @\/wrong@ mark: the line it names, and why.
data Mark = Mark
  { markTarget :: Text
  -- ^ A line id in lower case, or a criterion label in upper case.
  , markReason :: Text
  }
  deriving stock (Eq, Show)

-- | One @\/wrong <id> [reason]@ command, or 'Nothing' when the comment is not one.
parseMark :: Text -> Maybe Mark
parseMark body = do
  groups <- captures markPattern (firstLineOf body)
  case groups of
    target : reason : _ -> Just Mark{markTarget = normalTarget target, markReason = reasonOf reason (drop 1 (linesOf body))}
    _ -> Nothing
  where
    reasonOf first rest = trim (T.intercalate " " (first : filter (not . isQuoted) rest))
    isQuoted line = T.isPrefixOf ">" (T.stripStart line)
    trim = cut 1000 . T.unwords . T.words

-- | A line id in lower case, a criterion label in upper case.
normalTarget :: Text -> Text
normalTarget target
  | T.length target == 6 && T.all (`elem` ("0123456789abcdef" :: String)) (T.toLower target) = T.toLower target
  | otherwise = T.toUpper target

firstLineOf :: Text -> Text
firstLineOf = T.dropWhileEnd (== '\r') . T.takeWhile (/= '\n')

markPattern :: Regex
markPattern = regexI "^/wrong\\s+[#`]*([0-9a-f]{6}|[ad][1-9]\\d{0,2})[`:,.;)]*(?:\\s+(.*))?$"
