-- | The sources of one line, as the comment names them. A web address the
-- second read confirmed is a link, when it can be written so that the
-- checks before posting read no mention in it; every other address is
-- code, so the comment links nothing the verify job did not open. The
-- addresses are also what the posting policy allows the comment to link.
module Dfreview.Post.Render.Sources
  ( sourceWords
  , sourcesEnd
  , numberedSources
  , confirmedUrls
  , linkAddress
  ) where

import Data.Char (isAlphaNum, isAscii, ord)
import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Escape (codeOf, plain)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Write.Check (liveMentions)
import Numeric (showHex)

-- | A source as a line names it: the words, and the address a reader
-- looks up. A source without an address is words alone.
type Source = (Text, Maybe Text)

-- | One source: a link when the address is a confirmed web address and
-- has a form to link, else the words with the address as code.
-- Markdown reads a character reference in a link's address as the
-- character it names, so each "&" is written "&amp;", which it reads back
-- as "&".
sourceWord :: Rechecked -> Source -> Text
sourceWord rechecked (words0, Just url)
  | isConfirmed rechecked url, Just address <- linkAddress url = "[" <> plain 80 words0 <> "](<" <> T.replace "&" "&amp;" address <> ">)"
  | otherwise = plain 120 words0 <> " " <> codeOf url
sourceWord _ (words0, Nothing) = plain 120 words0

-- | Whether an address is a web address the second read confirmed.
isConfirmed :: Rechecked -> Text -> Bool
isConfirmed rechecked url = url `elem` confirmedUrls rechecked

-- | A confirmed address as Markdown reads it back from the comment's link,
-- or 'Nothing' when it is shown as code. The checks before posting read an
-- @\@@ in an address as a mention, so the letter or digit after one is
-- written in its percent form, which RFC 3986 holds to be the same
-- address. Not every host reads it so; on a host not in 'readsPercent' an
-- address that holds an @\@@ is shown as code.
linkAddress :: Text -> Maybe Text
linkAddress url
  | not ("@" `T.isInfixOf` url) = Just url
  | any (`T.isPrefixOf` url) readsPercent, null (liveMentions written) = Just written
  | otherwise = Nothing
  where
    written = T.concat (zipWith percent (' ' : T.unpack url) (T.unpack url))
    -- a letter or digit after an "@" in its percent form, in capitals as RFC 3986 asks
    percent before c
      | before == '@' && isAscii c && isAlphaNum c = "%" <> T.toUpper (T.pack (showHex (ord c) ""))
      | otherwise = T.singleton c

-- | The hosts on which an address that holds an @\@@ may still be a link,
-- because they open the percent form as the same page. @www.github.com@
-- and @npmjs.com@ redirect to the same path on the hosts beside them.
readsPercent :: [Text]
readsPercent = ["https://github.com/", "https://www.github.com/", "https://www.npmjs.com/", "https://npmjs.com/"]

-- | Every web address the second read confirmed, in a stable order: the
-- sources of the confirmed claims that a reader can open. A run's id, a
-- Scan path or a code check's id is not one, so a link to it would lead
-- nowhere. With the delivery comments' addresses, these are the only
-- addresses a comment may link.
confirmedUrls :: Rechecked -> [Text]
confirmedUrls rechecked = nub (concatMap (filter isWeb . claimSources) claims)
  where
    claims = Map.elems (recheckedClaims rechecked)
    isWeb url = any (`T.isPrefixOf` T.toLower url) ["https://", "http://"]

-- | The words of several sources, joined with semicolons.
sourceWords :: Rechecked -> [Source] -> Text
sourceWords rechecked sources = T.intercalate "; " (map (sourceWord rechecked) sources)

-- | How a line that names sources ends: the words of its sources, or
-- nothing when it has none.
sourcesEnd :: Rechecked -> [Source] -> Text
sourcesEnd rechecked = \case
  [] -> ""
  sources -> " Sources: " <> sourceWords rechecked sources <> "."

-- | The sources of a criterion's line, in the order the verdict cites its
-- claims. A claim's first address is its source.
numberedSources :: Rechecked -> [Text] -> [Source]
numberedSources rechecked ids =
  [ (claimSummary claim, firstOf (claimSources claim))
  | ident <- ids
  , Just claim <- [Map.lookup ident (recheckedClaims rechecked)]
  ]
  where
    firstOf = \case
      [] -> Nothing
      url : _ -> Just url
