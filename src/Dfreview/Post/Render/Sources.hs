-- | The sources of one line, as the comment names them: those of a claim the
-- second read confirmed, what a gate read, the page a code check names, or a
-- line of the proposal. Each is named by what tells it from the others, so
-- that a reader need not open it to know what it is. A web address is a link,
-- when it can be written so that the checks before posting read that address
-- and no mention in it; every other address is code. The addresses are also
-- what the posting policy allows the comment to link.
module Dfreview.Post.Render.Sources
  ( Source
  , sourceWords
  , sourcesEnd
  , numberedSources
  , lineOfProposal
  , confirmedUrls
  , linkAddress
  ) where

import Data.Char (isAlphaNum, isAscii, isDigit, ord)
import Data.Containers.ListUtils (nubOrd)
import Data.List (inits, tails)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (dropScheme, isWeb, pathParts)
import Dfreview.Markdown (withoutEndMarks)
import Dfreview.Post.Escape (codeOf, plain)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Text (cutMiddle, firstWithin)
import Dfreview.Types.Check (Check (..), checkWithId, foldedDetail)
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim (..), notVerifiable, quotedPage, reasonWords)
import Dfreview.Types.Milestone (Proposal)
import Dfreview.Verify.Claims.Common (fileLinesWords, linesWords, proposalUrl)
import Dfreview.Write.Check (liveMentions)
import Numeric (showHex)

-- | A source as a line names it: the words, and the address a reader
-- looks up. A source without an address is words alone.
type Source = (Text, Maybe Text)

-- | One source: a link when the address is a web address and has a form to
-- link, else the words with the address as code. Words longer than a fold
-- shows those of a check ('foldedDetail') lose their middle, since a check
-- names its paths before it says what it found of them.
-- Markdown reads a character reference in a link's address as the
-- character it names, so each "&" is written "&amp;", which it reads back
-- as "&".
sourceWord :: Source -> Text
sourceWord (words0, source) = case source of
  Just url
    | isWeb url, Just address <- linkAddress url -> "[" <> shown <> "](<" <> T.replace "&" "&amp;" address <> ">)"
    | otherwise -> shown <> " " <> codeOf url
  Nothing -> shown
  where
    shown = plain foldedDetail (cutMiddle foldedDetail (foldedDetail `div` 2) words0)

-- | A source's address as Markdown reads it back from the comment's link,
-- or 'Nothing' when it is shown as code. The checks before posting read an
-- @\@@ in an address as a mention, so the letter or digit after one is
-- written in its percent form, which RFC 3986 holds to be the same
-- address. Not every host reads it so; on a host not in 'readsPercent' an
-- address that holds an @\@@ is shown as code.
linkAddress :: Text -> Maybe Text
linkAddress url
  -- with one of these in it, Markdown can read another address back
  | T.any (`elem` ("<>\\" :: String)) url = Nothing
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
-- nowhere. With what the gates read, the pages the code checks name, the
-- lines of the proposal on which the criteria start or an amount for the
-- milestone stands, the addresses of the grantee's comments and the page of
-- the review's own run, these are the only addresses a comment may link.
confirmedUrls :: Rechecked -> [Text]
confirmedUrls rechecked = nubOrd (concatMap (filter isWeb . claimSources) claims)
  where
    claims = Map.elems (recheckedClaims rechecked)

-- | The words of several sources, joined with semicolons.
sourceWords :: [Source] -> Text
sourceWords = T.intercalate "; " . map sourceWord

-- | How a line that names sources ends: the words of its sources, or
-- nothing when it has none.
sourcesEnd :: [Source] -> Text
sourcesEnd = \case
  [] -> ""
  sources -> " Sources: " <> sourceWords sources <> "."

-- | The sources of the claims a line cites, a criterion's or a dropped
-- ask's, in the order it cites them. A claim's first address is its source.
-- A source in the same words at the same address is named once; the verdict
-- keeps every claim.
numberedSources :: Rechecked -> [Text] -> [Source]
numberedSources rechecked ids =
  nubOrd
    [ (claimWords (recheckedChecks rechecked) claim, listToMaybe (claimSources claim))
    | ident <- ids
    , Just claim <- [Map.lookup ident (recheckedClaims rechecked)]
    ]

-- | A line of the proposal, by its number.
lineOfProposal :: Proposal -> Int -> Source
lineOfProposal proposal line = (linesWords line line <> " of the proposal", Just (proposalUrl proposal (Just (line, line))))

-- | The words that name a claim to a reader: its summary, which is what the
-- model reads of it, but for four kinds. A claim that could not be verified
-- gives its reason in words, without the reason's code and the searches made.
-- A file whose summary is long loses the commit, then the repository, then
-- parts of its path. A page is named by its address, and a code check by what
-- it found. Of the others a summary longer than 'summaryLength' loses its
-- middle, since that of a run gives its command before it says how the run
-- ended.
claimWords :: [Check] -> VerifiedClaim -> Text
claimWords checks claim = case claimInput claim of
  NotVerifiable reason _ -> notVerifiable (reasonWords reason)
  TextAtRef repo path from to ->
    let place = shortened (T.pack path) <> " " <> fileLinesWords path from to
     in firstWithin placeLength [claimSummary claim, place <> " in " <> repo] place
  CodeCheck ident | Just check <- checkWithId checks ident -> foundWords check
  input | Just url <- quotedPage input -> "quote from " <> shortened (dropScheme url)
  _ -> cutMiddle summaryLength (summaryLength `div` 2) (claimSummary claim)

-- | The most characters of a claim's summary that its source shows.
summaryLength :: Int
summaryLength = 240

-- | What a code check found, and after it what the check looked at where that
-- is not named yet. Its rule and its status are left out: before what it
-- found they would read as a judgement of the source.
foundWords :: Check -> Text
foundWords check
  | subject `T.isInfixOf` found = found
  | otherwise = found <> " (" <> shortened (dropScheme subject) <> ")"
  where
    found = withoutEndMarks (checkDetail check)
    subject = checkSubject check

-- | A path or an address, with an ellipsis for parts of its middle where it
-- is longer than 'placeLength'. The last part stays, since it names the file,
-- and so does a number, which may be a pull request's. The first three stay
-- where they can, as they end with the repository in an address on GitHub.
-- One that is still too long without its middle is given whole.
shortened :: Text -> Text
shortened place = firstWithin placeLength (place : withoutMiddle) place
  where
    parts = pathParts place
    withoutMiddle =
      [ T.intercalate "/" (first <> ["…"] <> end)
      | (first, others) <- map (`splitAt` parts) [3, 2, 1]
      , (middle@(_ : _), end@(_ : _)) <- zip (inits others) (tails others)
      , not (any (T.all isDigit) middle)
      ]

-- | The most characters of a file's words, a path or an address, where it
-- has a shorter form.
placeLength :: Int
placeLength = 80
