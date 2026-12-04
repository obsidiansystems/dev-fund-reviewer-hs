-- | The commit a repository delivers: which tag or commit the report
-- names, and whether GitHub's own times show it was there when the report
-- was posted. The pure part chooses among the ones GitHub resolved; the
-- reads are thin.
module Dfreview.Checks.Delivered
  ( -- * What the report cites
    CitedRef (..)
  , citedRefs
    -- * The choice among the ones GitHub has
  , ResolvedRef (..)
  , chooseRef
    -- * The target
  , deliveredTarget
  , targetBeforeReport
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime)
import Dfreview.Config (Rules, check)
import Dfreview.GitHub (GitHub (..), GhError (..), ghGet)
import Dfreview.Regex (Regex, allCaptures, matches, regex, regexI)
import Dfreview.Types.Check (Check, Status (..))
import Dfreview.Types.Milestone (ReportComment (..), Target (..))

-- | The list in words: @a@, @a and b@, @a, b and c@.
sentenceList :: [Text] -> Text
sentenceList = \case
  [] -> ""
  [x] -> x
  xs -> T.intercalate ", " (init xs) <> " and " <> last xs

-- | A tag or commit the report names, and how the report says it:
-- @release v1.2.0@, @commit abc012345678@, @tag v1.2.0@.
data CitedRef = CitedRef
  { citedRefName :: Text
  , citedRefHow :: Text
  }
  deriving stock (Eq, Show)

-- | What a report's link cites: a release's page or one of its files, by
-- the release's tag; a commit, or a file or a folder at one, by its sha;
-- a file or a folder at a version, by the tag's name.
linkCitations :: Text -> [CitedRef]
linkCitations link = concat [tagOf, commitOf, treeOf, versionOf]
  where
    tagOf = [CitedRef r ("release " <> r) | r <- firstGroup releaseTag]
    commitOf = [CitedRef s ("commit " <> T.take 12 s) | s <- firstGroup commitSha]
    treeOf = [CitedRef s ("commit " <> T.take 12 s) | s <- firstGroup treeSha]
    versionOf = [CitedRef v ("tag " <> v) | v <- firstGroup treeTag]
    firstGroup pattern = case allCaptures pattern link of
      ((value : _) : _) -> [value]
      _ -> []

releaseTag :: Regex
releaseTag = regex "^https://github\\.com/[^/]+/[^/]+/releases/(?:tag|download)/([^/#?]+)"

commitSha :: Regex
commitSha = regex "^https://github\\.com/[^/]+/[^/]+/commit/([0-9a-f]{7,40})"

treeSha :: Regex
treeSha = regex "^https://github\\.com/[^/]+/[^/]+/(?:tree|blob)/([0-9a-f]{7,40})(?:[/#?]|$)"

treeTag :: Regex
treeTag = regex "^https://github\\.com/[^/]+/[^/]+/(?:tree|blob)/(v?[0-9]+\\.[0-9]+\\.[0-9]+[^/#?]*)"

-- | A version written in the report's own words: @v1.2.3@, at a sentence's
-- end too. What stands around it keeps an address, a package version or a
-- file name from counting.
textVersions :: Text -> [Text]
textVersions = concatMap takeFirst . allCaptures versionPattern
  where
    takeFirst = \case
      (_ : version : _) -> [version]
      _ -> []
    versionPattern =
      regex "(^|[^\\w.@/-])(v[0-9]+\\.[0-9]+\\.[0-9]+(?:-[\\w-]+)*(?:\\+[\\w-]+)*)(?![\\w-]|\\.[a-zA-Z])"

-- | The tags and commits a report names: the ones its links give first (a
-- link fixes the code; a name in the words may be another repository's),
-- then the versions of the text. Each once, first spelling kept.
citedRefs :: [Text] -> Text -> [CitedRef]
citedRefs reportLinks reportText = foldl' keep [] (linkCitationsOf <> textCitationsOf)
  where
    keep found cited
      | any ((== citedRefName cited) . citedRefName) found = found
      | otherwise = found <> [cited]
    linkCitationsOf = concatMap linkCitations reportLinks
    textCitationsOf = [CitedRef v ("tag " <> v) | v <- textVersions reportText]

-- | What GitHub answered for a citation: the commit the ref points at, and
-- the time its committer set, which anyone can set.
data ResolvedRef = ResolvedRef
  { resolvedCited :: CitedRef
  , resolvedSha :: Text
  , resolvedCommitterAt :: UTCTime
  }
  deriving stock (Eq, Show)

-- | The citation the report delivers: the newest one whose commit was made
-- by the time the report was written. A citation whose commit came later
-- was re-pointed, so no citation fixes the code and the branch head is
-- taken instead. 'Nothing' when no citation is at or before the report.
chooseRef :: UTCTime -> [ResolvedRef] -> Maybe ResolvedRef
chooseRef reportAt resolved = case madeByReport of
  [] -> Nothing
  refs -> Just (newest refs)
  where
    madeByReport = filter ((<= reportAt) . resolvedCommitterAt) resolved
    newest = foldr1 newer
    newer a b = if resolvedCommitterAt a >= resolvedCommitterAt b then a else b

-- | A commit of the API, with the date its committer set.
data CommitAnswer = CommitAnswer
  { commitAnswerSha :: Text
  , commitAnswerDate :: UTCTime
  }
  deriving stock (Eq, Show)

instance FromJSON CommitAnswer where
  parseJSON = withObject "commit" $ \o ->
    CommitAnswer <$> o .: "sha" <*> (o .: "commit" >>= (.: "committer") >>= (.: "date"))

-- | A commit made in the report's second is found by the lookup that asks
-- for commits up to one second after the report.
isoOf :: UTCTime -> Text
isoOf at = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (addUTCTime 1 at))

-- | The commit GitHub has for a citation; 'Nothing' when GitHub does not
-- have the ref or could not be read.
lookupRef :: GitHub -> Text -> CitedRef -> IO (Maybe ResolvedRef)
lookupRef gh repo cited = do
  answer <- ghGet gh ("repos/" <> repo <> "/commits/" <> citedRefName cited)
  pure $ case answer of
    Right commit -> Just (ResolvedRef cited (commitAnswerSha commit) (commitAnswerDate commit))
    Left _ -> Nothing

-- | The sha of the branch's head at the report, from the one commit GitHub
-- lists up to then.
headAtReport :: GitHub -> Text -> UTCTime -> IO (Maybe Text)
headAtReport gh repo reportAt = do
  answer <- ghGet gh ("repos/" <> repo <> "/commits?until=" <> isoOf reportAt <> "&per_page=1")
  pure $ case answer of
    Right (commit : _) -> Just (commitAnswerSha commit)
    _ -> Nothing

-- | Whether a time the team cannot set shows the commit was in the
-- repository when the report was posted: a check suite GitHub created for
-- it, or a push that made it or held it. Only the committer's date is the
-- team's word, so it shows nothing.
commitShownBeforeReport :: GitHub -> UTCTime -> Text -> Text -> IO Bool
commitShownBeforeReport gh reportAt repo sha = do
  suites <-
    ghGet gh ("repos/" <> repo <> "/commits/" <> sha <> "/check-suites?per_page=100") ::
      IO (Either GhError [SuiteAnswer])
  let suitesShown = case suites of
        Right list -> any (\s -> maybe False (<= reportAt) (suiteCreatedAt s)) list
        Left _ -> False
  if suitesShown
    then pure True
    else pushShows gh repo sha reportAt

-- | Whether GitHub's record of pushes to the default branch holds a push
-- of the commit before the report: one that made it the head.
pushShows :: GitHub -> Text -> Text -> UTCTime -> IO Bool
pushShows gh repo sha reportAt = do
  branch <- defaultBranch gh repo
  case branch of
    Nothing -> pure False
    Just name -> do
      answer <-
        ghGet gh ("repos/" <> repo <> "/activity?ref=refs%2Fheads%2F" <> name <> "&per_page=100") ::
          IO (Either GhError [PushAnswer])
      pure $ case answer of
        Right pushes -> any (\p -> pushAfter p == sha && maybe False (<= reportAt) (pushAt p)) pushes
        Left _ -> False

defaultBranch :: GitHub -> Text -> IO (Maybe Text)
defaultBranch gh repo = do
  answer <- ghGet gh ("repos/" <> repo)
  pure $ case answer of
    Right repository -> Just (repoDefaultBranch repository)
    Left _ -> Nothing

data RepoAnswer = RepoAnswer {repoDefaultBranch :: Text}

instance FromJSON RepoAnswer where
  parseJSON = withObject "repository" $ \o -> RepoAnswer <$> o .: "default_branch"

data PushAnswer = PushAnswer
  { pushAfter :: Text
  , pushAt :: Maybe UTCTime
  }

instance FromJSON PushAnswer where
  parseJSON = withObject "push" $ \o -> PushAnswer <$> o .: "after" <*> o .:? "timestamp"

data SuiteAnswer = SuiteAnswer {suiteCreatedAt :: Maybe UTCTime}

instance FromJSON SuiteAnswer where
  parseJSON = withObject "check suite" $ \o -> SuiteAnswer <$> o .:? "created_at"

-- | The repository's delivered commit, with the MS-REF check that says how
-- it was fixed. A citation GitHub resolves and shows was there (the report
-- names it, or GitHub's own times do) is the delivery. None cited, or none
-- that resolves: the branch head at the report, and every check at it is a
-- guess the report did not fix.
deliveredTarget :: Rules -> GitHub -> UTCTime -> Text -> [Text] -> Text -> [ReportComment] -> IO (Target, Check)
deliveredTarget rules gh reportAt repo reportLinks reportText reports = do
  resolved <- catMaybes <$> mapM (lookupRef gh repo) (citedRefs reportLinks reportText)
  case chooseRef reportAt resolved of
    Just pick -> shownTarget pick resolved
    Nothing -> guessedTarget resolved
  where
    named = reportNamesSha reports

    -- Whether a report comment holds the commit's full sha, which the team
    -- wrote when the report was posted: the one time they cannot edit.
    reportNamesSha reps targetSha =
      not (T.null targetSha)
        && any (\c -> matches (shaPattern targetSha) (reportBody c)) reps

    shaPattern sha = regexI ("(^|[^0-9a-f])" <> sha <> "($|[^0-9a-f])")

    shownTarget pick _citedOthers = do
      let sha = resolvedSha pick
          cited = resolvedCited pick
      before <- commitShownBeforeReport gh reportAt repo sha
      let namedFull = named sha
          shown = before || namedFull
      pure
        ( Target
            { targetRepo = repo
            , targetSha = sha
            , targetHow = citedRefHow cited <> " named in the delivery report"
            , targetGuessed = False
            , targetBeforeReport = shown
            }
        , check rules "MS-REF" (statusOf shown) repo (detailOf cited sha shown)
        )

    statusOf shown = if shown then Pass else Unverified

    detailOf cited sha shown
      | shown =
          citedRefHow cited
            <> " of "
            <> repo
            <> " is commit "
            <> T.take 12 sha
            <> ", and GitHub's own times show it was there when the report was posted."
      | otherwise =
          citedRefHow cited
            <> " of "
            <> repo
            <> " is commit "
            <> T.take 12 sha
            <> ", and only the date its committer set shows it was there before the report, which anyone can set."

    guessedTarget citedOthers = do
      headSha <- headAtReport gh repo reportAt
      pure $ case headSha of
        Nothing ->
          ( Target
              { targetRepo = repo
              , targetSha = ""
              , targetHow = "no commit before the report could be read"
              , targetGuessed = True
              , targetBeforeReport = False
              }
          , check rules "MS-REF" Unverified repo "No commit of the repository before the delivery report could be read."
          )
        Just sha ->
          ( Target
              { targetRepo = repo
              , targetSha = sha
              , targetHow = "last commit before the delivery report"
              , targetGuessed = True
              , targetBeforeReport = False
              }
          , check rules "MS-REF" Unverified repo (guessDetail citedOthers sha)
          )

    guessDetail citedOthers sha
      | null (citedRefs reportLinks reportText) =
          "The delivery report names no tag or commit for "
            <> repo
            <> ", so the delivered version is not fixed. Checks use the branch head at the report, "
            <> T.take 12 sha
            <> "."
      | otherwise =
          "The delivery report names "
            <> namedWords citedOthers
            <> ", which "
            <> (if length citedOthers == 1 then "does not exist" else "do not exist")
            <> " in "
            <> repo
            <> ". Checks use the branch head at the report, "
            <> T.take 12 sha
            <> "."

    namedWords [] = "no tag or commit"
    namedWords refs = sentenceList (map (citedRefHow . resolvedCited) refs)
