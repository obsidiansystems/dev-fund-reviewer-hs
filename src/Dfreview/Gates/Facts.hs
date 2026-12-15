-- | Reading what the gates decide on.
--
-- Every gate is a pure function of what was read; this module does the
-- reads. Each gatherer is small, catches every failure of its own reads
-- into an @Either Text@, and never throws: a failed read is part of what a
-- gate reports as unknown, not an end of the run.
module Dfreview.Gates.Facts
  ( -- * The Fund repository's API
    fundRepo

    -- * Reads for one gate
  , readIssue
  , readOpenPulls
  , readIssueFor
  , readBlockers
  , readLinkedPr
  , sectionTextOf
  ) where

import Data.Aeson (FromJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Gates.Deps.Types (Blocker (..), LinkedPr (..), OpenPull (..))
import Dfreview.GitHub (GhError (..), GitHub (..), Issue (..), Pull (..), PullState (..), describeError, getPull, ghGet, ghGetAll, ghGraphqlRead)
import Dfreview.Text (lineRange)
import Dfreview.Types.Milestone (Proposal (..))

-- | One milestone issue of the Fund repository, or why it could not be
-- read.
readIssue :: GitHub -> Int -> IO (Either Text Issue)
readIssue gh number = around (ghGet gh ("repos/" <> fundRepo <> "/issues/" <> T.pack (show number)))

around :: IO (Either GhError a) -> IO (Either Text a)
around read_ = either (Left . describeError) Right <$> read_

-- | The open pull requests of the Fund repository with the paths each
-- changes: one GraphQL query per hundred pull requests, at most three, and
-- at most one hundred paths of each. Why the read failed, when it did.
readOpenPulls :: GitHub -> IO (Either Text [OpenPull])
readOpenPulls gh = go (3 :: Int) Nothing []
  where
    (owner, name) = T.breakOn "/" fundRepo
    go pagesLeft cursor found
      | pagesLeft == 0 = pure (Left "the Fund repository has more than 300 open pull requests")
      | otherwise = do
          answer <-
            ghGraphqlRead gh openPullsQuery $
              object ["owner" .= owner, "name" .= T.drop 1 name, "after" .= cursor]
          case answer of
            Left err -> pure (Left (describeError err))
            Right (OpenPullsPage pulls next) -> case next of
              Nothing -> pure (Right (found <> pulls))
              Just more -> go (pagesLeft - 1) (Just more) (found <> pulls)

openPullsQuery :: Text
openPullsQuery =
  "query($owner: String!, $name: String!, $after: String) {\
  \ repository(owner: $owner, name: $name) {\
  \ pullRequests(states: OPEN, first: 100, after: $after) {\
  \ pageInfo { hasNextPage endCursor }\
  \ nodes { number title url files(first: 100) { nodes { path } } } } } }"

-- | One page of open pull requests, and the cursor of the next page.
data OpenPullsPage = OpenPullsPage [OpenPull] (Maybe Text)

instance FromJSON OpenPullsPage where
  parseJSON = withObject "open pull requests" $ \o -> do
    connection <- o .: "repository" >>= (.: "pullRequests")
    pageInfo <- connection .: "pageInfo"
    hasNext <- pageInfo .: "hasNextPage"
    cursor <- pageInfo .:? "endCursor"
    pulls <- connection .: "nodes" >>= mapM pull
    pure (OpenPullsPage pulls (if hasNext then cursor else Nothing))
    where
      pull = withObject "pull request" $ \p -> do
        files <- p .:? "files"
        paths <- maybe (pure []) (\f -> f .: "nodes" >>= mapM (withObject "file" (.: "path"))) files
        number <- p .: "number"
        title <- p .: "title"
        url <- p .: "url"
        pure OpenPull{openPullNumber = number, openPullTitle = title, openPullUrl = url, openPullFiles = paths}

-- | The milestone issue another reference names, for the prior-milestones
-- check: an issue's labels and state decide whether it was accepted.
readIssueFor :: GitHub -> Int -> IO (Either Text Issue)
readIssueFor = readIssue

-- | The GitHub @blocked by@ links of the milestone issue, at most three
-- pages.
readBlockers :: GitHub -> Int -> IO (Either Text [Blocker])
readBlockers gh number = do
  answer <-
    around (ghGetAll gh 3 ("repos/" <> fundRepo <> "/issues/" <> T.pack (show number) <> "/dependencies/blocked_by"))
  pure (map toBlocker <$> answer)

-- | One answer's address tells which repository and issue it blocks by.
toBlocker :: BlockerAnswer -> Blocker
toBlocker answer =
  Blocker
    { blockerRepo = blockerRepoOf (blockerAnswerUrl answer)
    , blockerNumber = blockerNumberOf (blockerAnswerUrl answer)
    , blockerUrl = blockerAnswerUrl answer
    , blockerState = fromMaybe "open" (blockerAnswerState answer)
    , blockerTitle = fromMaybe "" (blockerAnswerTitle answer)
    }

-- | One GitHub @blocked by@ answer, as the dependencies endpoint gives it.
data BlockerAnswer = BlockerAnswer
  { blockerAnswerUrl :: Text
  , blockerAnswerState :: Maybe Text
  , blockerAnswerTitle :: Maybe Text
  }

instance FromJSON BlockerAnswer where
  parseJSON = withObject "blocker" $ \o -> do
    url <- o .: "html_url"
    state <- o .:? "state"
    title <- o .:? "title"
    pure BlockerAnswer{blockerAnswerUrl = url, blockerAnswerState = state, blockerAnswerTitle = title}

-- | "https://github.com/owner/repo/issues/7", or a pull's address.
blockerRepoOf :: Text -> Text
blockerRepoOf url = case drop 3 (T.splitOn "/" url) of
  (owner : repo : _) -> owner <> "/" <> repo
  _ -> fundRepo

-- | The last part of the address, when it is a number.
blockerNumberOf :: Text -> Int
blockerNumberOf url = case reverse (T.splitOn "/" url) of
  (last' : _) -> fromMaybe 0 (readMaybeInt last')
  [] -> 0

readMaybeInt :: Text -> Maybe Int
readMaybeInt text = case reads (T.unpack text) of
  (n, "") : _ -> Just n
  _ -> Nothing

-- | One PR of another repository, for the linked-prs check: whether it is
-- merged, or why it could not be read.
readLinkedPr :: GitHub -> Text -> Text -> Int -> IO (Either Text LinkedPr)
readLinkedPr gh owner repo number = do
  answer <- around (getPull gh (owner <> "/" <> repo) number)
  pure $ Right $ case answer of
    Left _ ->
      LinkedPr
        { linkedPrRepo = owner <> "/" <> repo
        , linkedPrNumber = number
        , linkedPrUrl = address
        , linkedPrState = "unread"
        , linkedPrMerged = Nothing
        , linkedPrInCriteria = False
        , linkedPrOnCriterionLine = False
        }
    Right pull ->
      LinkedPr
        { linkedPrRepo = owner <> "/" <> repo
        , linkedPrNumber = number
        , linkedPrUrl = pullUrl pull
        , linkedPrState = pullStateName (pullState pull)
        , linkedPrMerged = Just (pullState pull == PullMerged)
        , linkedPrInCriteria = False
        , linkedPrOnCriterionLine = False
        }
  where
    address = "https://github.com/" <> owner <> "/" <> repo <> "/pull/" <> T.pack (show number)

pullStateName :: PullState -> Text
pullStateName = \case
  PullOpen -> "open"
  PullClosed -> "closed"
  PullMerged -> "merged"

-- | The milestone's text in the proposal, when the spec loader found its
-- section: the section, then the lines outside it that hold criteria of
-- the milestone.
sectionTextOf :: Proposal -> Maybe Text
sectionTextOf proposal = do
  (from, to) <- proposalSection proposal
  section <- lineRange from to (proposalText proposal)
  pure (T.intercalate "\n" (section : mapMaybe (\(a, b) -> lineRange a b (proposalText proposal)) (proposalParts proposal)))
