-- | Reading what the gates decide on.
--
-- Every gate is a pure function of what was read; this module does the
-- reads. Each gatherer is small, catches every failure of its own reads
-- into an @Either Text@, or gives a PR as unread, wholly or in part, and never
-- throws: a failed read is part of what a gate reports as unknown, not an end
-- of the run.
module Dfreview.Gates.Facts
  ( -- * The Fund repository's API
    fundRepo

    -- * Reads for one gate
  , readOpenPulls
  , readPriors
  , readBlockers
  , readLinkedPrs
  , readProposalLabels
  , sectionTextOf
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (FromJSON (..), object, withObject, (.:), (.:?), (.=))
import Data.Maybe (fromMaybe, isJust, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Gates.Deps.Types (Blocker (..), LinkedPr (..), OpenPull (..), Prior (..), PriorRef (..))
import Dfreview.GitHub (GhError (..), GitHub (..), Issue (..), Pull (..), describeError, getIssue, getPull, ghGet, ghGetAll, ghGraphql, logUnread)
import Dfreview.Kind (isMilestoneIssue)
import Dfreview.Spec.Proposal.File (CommitFile (..))
import Dfreview.Spec.Reference qualified as Reference
import Dfreview.Spec.Title (milestoneNumbers)
import Dfreview.Text (lineRange)
import Dfreview.Types.Milestone (Proposal (..))

around :: IO (Either GhError a) -> IO (Either Text a)
around read_ = either (Left . describeError) Right <$> read_

-- | The open pull requests of the Fund repository with the paths each
-- changes: one GraphQL query per hundred pull requests, at most three, and
-- 'readAllPaths' for each. Why the read failed, when it did.
readOpenPulls :: GitHub -> IO (Either Text [OpenPull])
readOpenPulls gh = go (3 :: Int) Nothing []
  where
    (owner, name) = T.breakOn "/" fundRepo
    go pagesLeft cursor found
      | pagesLeft == 0 = pure (Left "the Fund repository has more than 300 open pull requests")
      | otherwise = do
          answer <-
            ghGraphql gh openPullsQuery $
              object ["owner" .= owner, "name" .= T.drop 1 name, "after" .= cursor]
          case answer of
            Left err -> pure (Left (describeError err))
            Right (OpenPullsPage pulls next) -> case next of
              Nothing -> Right <$> mapM (readAllPaths gh) (found <> pulls)
              Just more -> go (pagesLeft - 1) (Just more) (found <> pulls)

openPullsQuery :: Text
openPullsQuery =
  "query($owner: String!, $name: String!, $after: String) {\
  \ repository(owner: $owner, name: $name) {\
  \ pullRequests(states: OPEN, first: 100, after: $after) {\
  \ pageInfo { hasNextPage endCursor }\
  \ nodes { number title url files(first: 100) { totalCount nodes { path changeType } } } } } }"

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
        number <- p .: "number"
        title <- p .: "title"
        url <- p .: "url"
        let bare = OpenPull{openPullNumber = number, openPullTitle = title, openPullUrl = url, openPullFiles = [], openPullAllRead = False}
        p .:? "files" >>= maybe (pure bare) (withFiles bare)
      withFiles bare files = do
        total <- files .: "totalCount"
        nodes <- files .: "nodes"
        paths <- mapM (.: "path") nodes
        changes <- mapM (.: "changeType") nodes
        -- of a renamed file GraphQL gives the new path alone
        pure bare{openPullFiles = paths, openPullAllRead = total <= length paths && notElem ("RENAMED" :: Text) changes}

-- | The pull request with the paths of all files it changes. Where the query
-- did not give them all, GitHub's list of the files does. When that list
-- cannot be read, or holds the 3,000 files that GitHub gives at most, the pull
-- request keeps the paths that the query gave.
readAllPaths :: GitHub -> OpenPull -> IO OpenPull
readAllPaths gh found
  | openPullAllRead found = pure found
  | otherwise = do
      answer <- ghGetAll gh 30 ("repos/" <> fundRepo <> "/pulls/" <> T.pack (show (openPullNumber found)) <> "/files")
      case answer of
        Left err -> found <$ logUnread (openPullUrl found <> "/files") "the dependencies gate does not know every path it changes" err
        Right files -> pure found{openPullFiles = concatMap pathsOf files, openPullAllRead = True}
  where
    pathsOf file = commitFileName file : maybeToList (commitFilePrevious file)

-- | The prior milestones that this issue depends on, each with its issues, for
-- the prior-milestones check. The Fund's issues are searched once, and only
-- when a milestone is named by its number. At most 'maxPriors' are looked up,
-- and the ones past them stay unread.
readPriors :: GitHub -> Issue -> [PriorRef] -> IO [Prior]
readPriors gh issue found = do
  siblings <- if any (isJust . priorMilestone) toRead then readSiblings gh issue else pure (Right [])
  priors <- mapM (readPrior gh siblings) toRead
  pure (priors <> [Prior ref (Left tooMany) | ref <- leftOut])
  where
    (toRead, leftOut) = splitAt maxPriors found
    tooMany = "the bot looks up at most " <> T.pack (show maxPriors)

-- | The most prior milestones that one review looks up.
maxPriors :: Int
maxPriors = 20

-- | One prior milestone: the issue it is named by, which a pull request is
-- not, or the issues of the same proposal whose title has its number.
readPrior :: GitHub -> Either Text [Issue] -> PriorRef -> IO Prior
readPrior gh siblings ref =
  Prior ref <$> case priorIssueNumber ref of
    Just number -> fmap (\answer -> [answer | not (issueIsPull answer)]) <$> around (getIssue gh fundRepo number)
    Nothing -> pure (filter isNamed <$> siblings)
  where
    isNamed sibling = any (`elem` milestoneNumbers (issueTitle sibling)) (priorMilestone ref)

-- | The proposal PR that an issue names, in its title or else in its body.
namedPr :: Issue -> Maybe Int
namedPr issue = Reference.proposalPr (issueTitle issue) (issueBody issue)

-- | The milestone issues of the proposal PR that this issue names, found by one
-- search for the PR's number in the titles of the Fund's issues.
readSiblings :: GitHub -> Issue -> IO (Either Text [Issue])
readSiblings gh issue = case named of
  Nothing -> pure (Left "the issue names no proposal PR")
  Just pr -> (>>= siblingsOf) <$> around (ghGet gh (search pr))
  where
    named = namedPr issue
    isSibling other = isMilestoneIssue other && namedPr other == named
    siblingsOf found
      | foundAll found = Right (filter isSibling (foundIssues found))
      | otherwise = Left "GitHub's search did not give every issue"
    search pr = "search/issues?q=repo:" <> fundRepo <> "+is:issue+in:title+" <> T.pack (show pr) <> "&per_page=100"

-- | The issues that a search gave, at most one page of them.
data FoundIssues = FoundIssues
  { foundIssues :: [Issue]
  -- ^ The issues in GitHub's answer.
  , foundAll :: Bool
  -- ^ Whether the answer holds every issue: GitHub did not cut the search
  -- short, and it counts no more issues than it gave.
  }

instance FromJSON FoundIssues where
  parseJSON = withObject "found issues" $ \o -> do
    issues <- o .: "items"
    total <- o .: "total_count"
    cutShort <- o .: "incomplete_results"
    pure FoundIssues{foundIssues = issues, foundAll = not cutShort && total <= length issues}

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

-- | The linked PRs with GitHub's answers, for the linked-prs check. At most
-- this many are read, and the ones past them stay unread.
readLinkedPrs :: GitHub -> Int -> [LinkedPr] -> IO [LinkedPr]
readLinkedPrs gh limit found = (<> leftOut) <$> mapM (readLinkedPr gh) toRead
  where
    (toRead, leftOut) = splitAt limit found

-- | One linked PR with its state, or the PR as it was found when it could not
-- be read.
readLinkedPr :: GitHub -> LinkedPr -> IO LinkedPr
readLinkedPr gh found = do
  answer <- getPull gh (linkedPrRepo found) (linkedPrNumber found)
  case answer of
    Left err -> found <$ logUnread (linkedPrUrl found) "the dependencies gate cannot tell whether it is merged" err
    Right pull -> pure found{linkedPrUrl = pullUrl pull, linkedPrState = Just (pullState pull)}

-- | The labels of the proposal PR, for the open-vote gate. When no proposal is
-- known, it is the PR that the issue names, and there are none when it names
-- none.
readProposalLabels :: GitHub -> Issue -> Maybe Proposal -> IO (Either Text [Text])
readProposalLabels gh issue proposal = case proposalPr <$> proposal <|> namedPr issue of
  Nothing -> pure (Right [])
  Just pr -> fmap pullLabels <$> around (getPull gh fundRepo pr)

-- | The milestone's text in the proposal, when the spec loader found its
-- section: the section, then the lines outside it that hold criteria of
-- the milestone.
sectionTextOf :: Proposal -> Maybe Text
sectionTextOf proposal = do
  (from, to) <- proposalSection proposal
  section <- lineRange from to (proposalText proposal)
  pure (T.intercalate "\n" (section : mapMaybe (\(a, b) -> lineRange a b (proposalText proposal)) (proposalParts proposal)))
