-- | Claims about text a person wrote: a quote on a web page, lines of a
-- delivery comment, lines of the issue or the proposal, and the claim that
-- something cannot be verified. Report text and page text are the team's
-- word unless the page can only be written by a listed third party.
module Dfreview.Verify.Claims.Texts
  ( verifyUrlText
  , verifyReportText
  , verifySpecText
  , verifyNotVerifiable
  , onlySearchesMade
  ) where

import Data.Char (isDigit)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Markdown (visible)
import Dfreview.Text (day)
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), SpecDoc (..), Standing (..), Trust (..), VerifiedClaim (..), reasonCode)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..), Target (..))
import Dfreview.Verify.Claims.Common
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Dfreview.Verify.Trust (trustOfUrl)

-- | A quote on a page. The quote is 12 to 200 characters and the page must
-- hold it, read with white space collapsed and case kept.
verifyUrlText :: Sources -> Facts -> ClaimInput -> Text -> Text -> IO (Either Text VerifiedClaim)
verifyUrlText sources facts input url quote
  | T.length quote < 12 || T.length quote > 200 = pure (Left "a quote is 12 to 200 characters")
  | otherwise = do
      answer <- sourcePage sources url
      case answer of
        Left why -> pure (Left ("the page could not be read: " <> why))
        Right page -> pure $ case quoteSpan quote page of
          Nothing -> Left ("the quote is not on the page " <> url)
          Just span' ->
            let trust = trustOfUrl (factsThirdParties facts) (map targetRepo (contextTargets (factsContext facts))) url
                standing = if trust == Independent then Observed else Stated
             in Right
                  ( verified
                      input
                      trust
                      standing
                      ("the page holds the quoted words: " <> url)
                      (quoteText span')
                      [url]
                  )

-- | Lines of a delivery comment, or of a later comment by the grantee. The
-- summary names the comment as a reader knows it: the delivery report, one
-- of its comments by its place, or a later comment by its day.
verifyReportText :: Sources -> Facts -> ClaimInput -> Int -> Int -> Int -> IO (Either Text VerifiedClaim)
verifyReportText _ facts input commentId from to =
  pure $ case find ((== commentId) . reportId) (delivery <> later) of
    Nothing -> Left ("comment " <> T.pack (show commentId) <> " is not one of the grantee's delivery or later comments")
    Just comment -> do
      sliced <- lineSlice from to (visible (reportBody comment))
      pure
        ( verified
            input
            Grantee
            Stated
            (linesWords from to <> " of " <> named comment)
            (quoteText sliced)
            [reportUrl comment]
        )
  where
    Context{contextDelivery = delivery, contextLater = later} = factsContext facts
    named comment = case lookup (reportId comment) (zip (map reportId delivery) [1 :: Int ..]) of
      Nothing -> "the grantee's later comment of " <> day (reportCreatedAt comment)
      Just n
        | length delivery == 1 -> "the delivery report"
        | otherwise -> "delivery comment " <> T.pack (show n)

-- | Lines of the issue body or of the approved proposal.
verifySpecText :: Sources -> Facts -> ClaimInput -> SpecDoc -> Int -> Int -> IO (Either Text VerifiedClaim)
verifySpecText _ facts input doc from to = case doc of
  IssueBody -> claimOn "the issue body" (issueRefBody issue) (issueRefUrl issue)
  ProposalText -> case specProposal (contextSpec (factsContext facts)) of
    Nothing -> pure (Left "the proposal text is not available in this review")
    Just proposal ->
      claimOn "the proposal" (proposalText proposal) (blobUrl fundRepo (proposalCommit proposal) (T.pack (proposalPath proposal)) (Just (from, to)))
  where
    issue = contextIssue (factsContext facts)
    claimOn name text address = pure $ do
      sliced <- lineSlice from to (visible text)
      pure
        ( verified
            input
            Independent
            Stated
            (linesWords from to <> " of " <> name)
            (quoteText sliced)
            [address]
        )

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
                ("not verifiable: " <> reasonCode reason <> searchedWords)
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
