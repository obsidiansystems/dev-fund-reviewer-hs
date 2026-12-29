-- | Claims about text a person wrote: a quote on a web page, lines of a
-- comment of the grantee's or of another account's, lines of the issue or the
-- proposal, and the claim that something cannot be verified. Report text and
-- page text are the team's word unless the page can only be written by a
-- listed third party. For a page that is itself what an item asks for, it is
-- a fact that the bot read the words there.
module Dfreview.Verify.Claims.Texts
  ( verifyUrlText
  , verifyReportText
  , verifyCommentText
  , verifySpecText
  , verifyNotVerifiable
  , onlySearchesMade
  ) where

import Data.Char (isDigit)
import Data.List (find)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (linksRepo)
import Dfreview.Config (fundRepo)
import Dfreview.Http (plainAddress)
import Dfreview.Markdown (ownText, shownChars, visible)
import Dfreview.Page (Page (..))
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), SpecDoc (..), Standing (..), Trust (..), VerifiedClaim (..), notVerifiable, reasonCode)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..), commentName, commentWithId, contextRepos)
import Dfreview.Verify.Claims.Common
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Network.URI (URI (..), URIAuth (..))

-- | A quote on a page. The quote is 12 to 200 characters and the page must
-- hold it, read with white space collapsed and case kept. Both are read
-- without the characters a reader does not see, as read_page shows a page.
verifyUrlText :: Sources -> Facts -> ClaimInput -> Text -> Text -> IO (Either Text VerifiedClaim)
verifyUrlText sources facts input url quote
  | T.length shown < 12 || T.length shown > 200 = pure (Left "a quote is 12 to 200 characters")
  | otherwise = do
      answer <- sourcePage sources url
      case answer of
        -- without the reason, which can repeat words of the page's server; read_page shows it in a data block
        Left _ -> pure (Left "the page could not be read")
        Right Page{pageAddress = answered, pageText = text} -> case quoteSpan shown (shownChars text) of
          Nothing -> pure (Left ("the quote is not on the page " <> url))
          Just span' -> do
            trust <- pageTrust sources facts url answered
            pure $ do
              standing <- pageStanding facts input trust [url, answered]
              pure (verified input trust standing ("the page holds the quoted words: " <> url) (quoteText span') [url])
  where
    shown = shownChars quote

-- | What a quote can support on a page of these addresses, the one cited
-- and the one that answered after redirects. On a page that only tells
-- about the work it is a fact when the page is a known third party's. On a
-- page that is itself what an item asks for, it is a fact that the bot read
-- the words there. A page of the Fund's repository or of a delivered one is
-- refused as such a page, since other claims read those.
pageStanding :: Facts -> ClaimInput -> Trust -> [Text] -> Either Text Standing
pageStanding facts input trust addresses = case input of
  DeliveredPage{}
    | any (`linksRepo` pages) (fundRepo : contextRepos (factsContext facts)) ->
        Left "a DELIVERED_PAGE claim quotes no page of the Fund's repository or of a delivered one: cite a delivered file with TEXT_AT_REF, a release with RELEASE_AT_DATE and any other page there with URL_TEXT"
    | otherwise -> Right Observed
  _ -> Right (if trust == Independent then Observed else Stated)
  where
    -- GitHub serves a repository's raw files, the changes of a pull request and its API's answers from hosts of their own
    pages = map (onSite . T.toLower) (mapMaybe hostAndPath addresses)
    onSite =
      T.replace "raw.githubusercontent.com" "github.com"
        . T.replace "patch-diff.githubusercontent.com/raw/" "github.com/"
        . T.replace "api.github.com/repos/" "github.com/"
    -- without the user, the port or the last full stop that an address can add to its host
    hostAndPath url = do
      address <- plainAddress url
      server <- uriAuthority address
      pure (T.dropWhileEnd (== '.') (T.pack (uriRegName server)) <> T.pack (uriPath address))

-- | Lines of a delivery comment, or of another comment by the grantee. The
-- summary names the comment by its 'commentName'.
verifyReportText :: Sources -> Facts -> ClaimInput -> Int -> Int -> Int -> IO (Either Text VerifiedClaim)
verifyReportText _ facts input commentId from to =
  pure $ case commentWithId context commentId of
    Nothing -> Left ("comment " <> T.pack (show commentId) <> " is not one of the grantee's comments in this review")
    Just comment -> do
      (summary, quote) <- quotedLines from to (commentName context comment) (visible (reportBody comment))
      pure (verified input Grantee Stated summary quote [reportUrl comment])
  where
    context = factsContext facts

-- | Lines of a comment that another account posted on the issue before the
-- report. They are that account's word, and the summary names the account.
-- The review does not know whose it is: the team can have a second account.
verifyCommentText :: Sources -> Facts -> ClaimInput -> Int -> Int -> Int -> IO (Either Text VerifiedClaim)
verifyCommentText _ facts input commentId from to = pure $ do
  comment <- maybe (Left noComment) Right (find ((== commentId) . reportId) (contextOthers (factsContext facts)))
  -- a line that the comment quotes from someone else is not that account's word
  (summary, quote) <- quotedLines from to ("a comment by " <> reportAuthor comment) (ownText (reportBody comment))
  own <- maybe (Left "the cited lines hold no words of that account's own") Right quote
  pure (verified input Web Stated summary (Just own) [reportUrl comment])
  where
    noComment = "comment " <> T.pack (show commentId) <> " is not one that another account posted before the report"

-- | Lines of the issue body or of the approved proposal.
verifySpecText :: Sources -> Facts -> ClaimInput -> SpecDoc -> Int -> Int -> IO (Either Text VerifiedClaim)
verifySpecText _ facts input doc from to = case doc of
  IssueBody -> claimOn "the issue body" (issueRefBody issue) (issueRefUrl issue)
  ProposalText -> case specProposal (contextSpec (factsContext facts)) of
    Nothing -> pure (Left "the proposal text is not available in this review")
    Just proposal ->
      claimOn "the proposal" (proposalText proposal) (proposalUrl proposal (Just (from, to)))
  where
    issue = contextIssue (factsContext facts)
    claimOn name text address = pure $ do
      (summary, quote) <- quotedLines from to name (visible text)
      pure (verified input Independent Stated summary quote [address])

-- | The claim that something cannot be verified, with the reason and the
-- searches made. A search that found nothing names at least one search.
-- Each search is named by its id, @s@ and a number.
verifyNotVerifiable :: Sources -> Facts -> ClaimInput -> Reason -> [Text] -> IO (Either Text VerifiedClaim)
verifyNotVerifiable _ _ input reason searched
  | reason == NotFoundAfterSearch && null searched =
      pure (Left "NOT_FOUND_AFTER_SEARCH needs the ids of the searches that answered and found nothing")
  | not (all isSearchId searched) = pure (Left searchIdsOnly)
  | otherwise =
      pure
        ( Right
            ( verified
                input
                Independent
                Unverifiable
                (notVerifiable (reasonCode reason <> searchedWords))
                Nothing
                []
            )
        )
  where
    searchedWords = case searched of
      [] -> ""
      ids -> " after " <> T.intercalate ", " ids

-- | The claim, refused when its searched list holds anything but the ids
-- of the searches made, @s1@ up to the count given.
onlySearchesMade :: Int -> VerifiedClaim -> Either Text VerifiedClaim
onlySearchesMade count claim
  | NotVerifiable _ searched <- claimInput claim, any (`notElem` made) searched = Left searchIdsOnly
  | otherwise = Right claim
  where
    made = [T.pack ("s" <> show n) | n <- [1 .. count]]

isSearchId :: Text -> Bool
isSearchId ident = case T.stripPrefix "s" ident of
  Just digits -> not (T.null digits) && T.all isDigit digits
  Nothing -> False

searchIdsOnly :: Text
searchIdsOnly = "searched holds only the search_id values that search_code returned"
