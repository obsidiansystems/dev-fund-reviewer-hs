-- | The sources of one line, as the comment names them. A web address the
-- second read confirmed is a link; every other address is code, so the
-- comment links nothing the verify job did not open. The addresses are
-- also what the posting policy allows the comment to link.
module Dfreview.Post.Render.Sources
  ( sourceWords
  , numberedSources
  , confirmedUrls
  ) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Text (code)
import Dfreview.Types.Claim (VerifiedClaim (..))

-- | A source as a line names it: the words, and the address a reader
-- looks up. A source without an address is words alone.
type Source = (Text, Maybe Text)

-- | One source: a link when the address is a confirmed web address,
-- else the words with the address as code.
sourceWord :: Rechecked -> Source -> Text
sourceWord rechecked (words0, Just url)
  | isConfirmed rechecked url = "[" <> plain 80 words0 <> "](<" <> url <> ">)"
  | otherwise = plain 120 words0 <> " " <> code url
sourceWord _ (words0, Nothing) = plain 120 words0

-- | Whether an address is a web address the second read confirmed.
isConfirmed :: Rechecked -> Text -> Bool
isConfirmed rechecked url = url `elem` confirmedUrls rechecked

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
