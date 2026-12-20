-- | The commit a repository delivers: which tag or commit the report
-- names, and whether GitHub's own times show it was there when the report
-- was posted. The pure part chooses among the ones GitHub resolved; the
-- reads are thin.
module Dfreview.Checks.Delivered
  ( -- * What the report cites
    CitedRef (..)
  , linkCitations
  , pathCitations
  , citedRefs

    -- * The choice among the ones GitHub has
  , ResolvedRef (..)
  , noSuchRef
  , chooseRef

    -- * The target
  , deliveredTarget
  , citedTarget
  , unreadTarget
  , guessedTarget
  , whyGuessed
  , targetBeforeReport
  , SuitePage
  , suiteBeforeReport
  , PushAnswer
  , pushedHead
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Either (fromRight, partitionEithers)
import Data.List (sortOn)
import Data.Maybe (catMaybes, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime)
import Dfreview.Checks.Url (linksInto)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.GitHub (GhError (..), GitHub (..), describeError, ghGet)
import Dfreview.Markdown (Heading (..), Link (..), headings, links)
import Dfreview.Regex (Regex, allCaptures, matches, regex, regexI)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone (ReportComment (..), Target (..))

-- | A tag or commit the report names, and how the report says it:
-- @release v1.2.0@, @commit abc012345678@, @tag v1.2.0@.
data CitedRef = CitedRef
  { citedRefName :: Text
  , citedRefHow :: Text
  }
  deriving stock (Eq, Show)

-- | A citation: the name of a tag or commit, and how the report says it.
citation :: Text -> Text -> CitedRef
citation name how = CitedRef{citedRefName = name, citedRefHow = how}

-- | What a report's link cites: a release's page or one of its files, by
-- the release's tag; a commit, or a file or a folder at one, by its sha;
-- a file or a folder at a version, by the tag's name.
linkCitations :: Text -> [CitedRef]
linkCitations = maybe [] pathCitations . T.stripPrefix "https://github.com/"

-- | What a link cites, read from the part of its address after the host.
pathCitations :: Text -> [CitedRef]
pathCitations path = concat [tagOf, commitOf, treeOf, versionOf]
  where
    tagOf = [citation r ("release " <> r) | r <- firstGroup releaseTag]
    commitOf = [citation s ("commit " <> T.take 12 s) | s <- firstGroup commitSha]
    treeOf = [citation s ("commit " <> T.take 12 s) | s <- firstGroup treeSha]
    versionOf = [citation v ("tag " <> v) | v <- firstGroup treeTag]
    firstGroup pattern = case allCaptures pattern path of
      ((value : _) : _) -> [value]
      _ -> []

releaseTag :: Regex
releaseTag = regex "^[^/]+/[^/]+/releases/(?:tag|download)/([^/#?]+)"

commitSha :: Regex
commitSha = regex "^[^/]+/[^/]+/commit/([0-9a-f]{7,40})"

treeSha :: Regex
treeSha = regex "^[^/]+/[^/]+/(?:tree|blob)/([0-9a-f]{7,40})(?:[/#?]|$)"

treeTag :: Regex
treeTag = regex "^[^/]+/[^/]+/(?:tree|blob)/(v?[0-9]+\\.[0-9]+\\.[0-9]+[^/#?]*)"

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

-- | The tags and commits a report names for a repository: the ones its
-- links into the repository give first (a link fixes the code; a name in
-- the words may be another repository's), then the versions of the text
-- in each section that links the repository, from a heading to the next.
-- Each once, first spelling kept.
citedRefs :: Text -> [Text] -> Text -> [CitedRef]
citedRefs repo reportLinks reportText = foldl' keep [] (linkCitationsOf <> textCitationsOf)
  where
    keep found ref
      | any ((== citedRefName ref) . citedRefName) found = found
      | otherwise = found <> [ref]
    linkCitationsOf = concatMap linkCitations (linksInto repo reportLinks)
    textCitationsOf =
      [ citation v ("tag " <> v)
      | (section, linked) <- cutBefore (map headingLine (headings reportText)) reportText
      , not (null (linksInto repo linked))
      , v <- textVersions section
      ]

-- | The parts of a text cut before each of the given lines, which come
-- in order, each with the addresses of the links that start in it.
cutBefore :: [Int] -> Text -> [(Text, [Text])]
cutBefore cuts text = zipWith part starts ends
  where
    textLines = T.lines text
    found = links text
    starts = 1 : filter (> 1) cuts
    ends = map (subtract 1) (drop 1 starts) <> [length textLines]
    part from to =
      ( T.unlines (take (to - from + 1) (drop (from - 1) textLines))
      , [linkUrl link | link <- found, linkLine link >= from, linkLine link <= to]
      )

-- | What GitHub answered for a citation: the commit the ref points at, and
-- the time its committer set, which anyone can set.
data ResolvedRef = ResolvedRef
  { resolvedCited :: CitedRef
  , resolvedSha :: Text
  , resolvedCommitterAt :: UTCTime
  }
  deriving stock (Eq, Show)

-- | The citation that fixes the delivered code: the newest one whose
-- commit was made by the time of the report. A citation whose commit was
-- made after the report cannot be what the report delivered, for example
-- a tag that was moved later. 'Nothing' when no citation is left.
chooseRef :: UTCTime -> [ResolvedRef] -> Maybe ResolvedRef
chooseRef reportAt =
  listToMaybe . sortOn (Down . resolvedCommitterAt) . filter ((<= reportAt) . resolvedCommitterAt)

-- | A commit of the API, with the date its committer set.
data CommitAnswer = CommitAnswer
  { commitAnswerSha :: Text
  , commitAnswerDate :: UTCTime
  }
  deriving stock (Eq, Show)

instance FromJSON CommitAnswer where
  parseJSON = withObject "commit" $ \o -> do
    sha <- o .: "sha"
    date <- o .: "commit" >>= (.: "committer") >>= (.: "date")
    pure CommitAnswer{commitAnswerSha = sha, commitAnswerDate = date}

-- | A commit made in the report's second is found by the lookup that asks
-- for commits up to one second after the report.
isoOf :: UTCTime -> Text
isoOf at = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" (addUTCTime 1 at))

-- | The commit GitHub has for a citation, 'Nothing' when GitHub has no
-- such tag or commit, or the citation and why GitHub could not be read.
lookupRef :: GitHub -> Text -> CitedRef -> IO (Either (CitedRef, Text) (Maybe ResolvedRef))
lookupRef gh repo ref = do
  answer <- ghGet gh ("repos/" <> repo <> "/commits/" <> citedRefName ref)
  pure $ case answer of
    Right commit -> Right (Just ResolvedRef{resolvedCited = ref, resolvedSha = commitAnswerSha commit, resolvedCommitterAt = commitAnswerDate commit})
    Left err
      | noSuchRef err -> Right Nothing
      | otherwise -> Left (ref, describeError err)

-- | Whether GitHub's error says the repository has no such tag or commit,
-- as against a read that failed. GitHub answers 422 for a name that is no
-- commit of the repository.
noSuchRef :: GhError -> Bool
noSuchRef = \case
  GhNotFound -> True
  GhStatus 422 _ -> True
  _ -> False

-- | The head of the default branch at the report, and whether it was found
-- by GitHub's record of pushes: where the record does not reach back to the
-- report, it is the one commit GitHub lists up to then, which goes by the
-- date its committer set.
headAtReport :: GitHub -> Text -> UTCTime -> IO (Maybe (Text, Bool))
headAtReport gh repo reportAt = do
  pushes <- branchPushes gh repo
  case pushedHead reportAt pushes of
    Just sha -> pure (Just (sha, True))
    Nothing -> do
      answer <- ghGet gh ("repos/" <> repo <> "/commits?until=" <> isoOf reportAt <> "&per_page=1")
      pure $ case answer of
        Right (commit : _) -> Just (commitAnswerSha commit, False)
        _ -> Nothing

-- | What the default branch held at the report, by GitHub's record of
-- pushes to it: what the last push by then left there. 'Nothing' when the
-- record holds no push made by then.
pushedHead :: UTCTime -> [PushAnswer] -> Maybe Text
pushedHead reportAt pushes = pushAfter <$> listToMaybe (sortOn (Down . pushAt) [push | push <- pushes, maybe False (<= reportAt) (pushAt push)])

-- | Whether a time the team cannot set shows the commit was in the
-- repository when the report was posted: a check suite GitHub created for
-- it, or a push that made it or held it. Only the committer's date is the
-- team's word, so it shows nothing.
commitShownBeforeReport :: GitHub -> UTCTime -> Text -> Text -> IO Bool
commitShownBeforeReport gh reportAt repo sha = do
  suites <-
    ghGet gh ("repos/" <> repo <> "/commits/" <> sha <> "/check-suites?per_page=100")
      :: IO (Either GhError SuitePage)
  let suitesShown = case suites of
        Right page -> suiteBeforeReport reportAt page
        Left _ -> False
  if suitesShown
    then pure True
    else pushShows gh repo sha reportAt

-- | Whether GitHub created one of the commit's check suites by the time
-- of the report.
suiteBeforeReport :: UTCTime -> SuitePage -> Bool
suiteBeforeReport reportAt (SuitePage suites) = any (\s -> maybe False (<= reportAt) (suiteCreatedAt s)) suites

-- | Whether GitHub's record of pushes to the default branch holds a push
-- of the commit before the report: one that made it the head.
pushShows :: GitHub -> Text -> Text -> UTCTime -> IO Bool
pushShows gh repo sha reportAt = any (\p -> pushAfter p == sha && maybe False (<= reportAt) (pushAt p)) <$> branchPushes gh repo

-- | GitHub's record of the newest pushes to the default branch, at most
-- 100; none when it could not be read.
branchPushes :: GitHub -> Text -> IO [PushAnswer]
branchPushes gh repo = do
  branch <- defaultBranch gh repo
  case branch of
    Nothing -> pure []
    Just name -> fromRight [] <$> ghGet gh ("repos/" <> repo <> "/activity?ref=refs%2Fheads%2F" <> name <> "&per_page=100")

defaultBranch :: GitHub -> Text -> IO (Maybe Text)
defaultBranch gh repo = do
  answer <- ghGet gh ("repos/" <> repo)
  pure $ case answer of
    Right repository -> Just (repoDefaultBranch repository)
    Left _ -> Nothing

data RepoAnswer = RepoAnswer {repoDefaultBranch :: Text}

instance FromJSON RepoAnswer where
  parseJSON = withObject "repository" $ \o -> RepoAnswer <$> o .: "default_branch"

-- | A push GitHub records: the commit it left as the branch's head, and
-- when it was made.
data PushAnswer = PushAnswer
  { pushAfter :: Text
  , pushAt :: Maybe UTCTime
  }

instance FromJSON PushAnswer where
  parseJSON = withObject "push" $ \o -> PushAnswer <$> o .: "after" <*> o .:? "timestamp"

data SuiteAnswer = SuiteAnswer {suiteCreatedAt :: Maybe UTCTime}

instance FromJSON SuiteAnswer where
  parseJSON = withObject "check suite" $ \o -> SuiteAnswer <$> o .:? "created_at"

-- | The check suites GitHub lists for a commit, at most 100.
newtype SuitePage = SuitePage [SuiteAnswer]

instance FromJSON SuitePage where
  parseJSON = withObject "check suites" $ \o -> SuitePage <$> o .: "check_suites"

-- | The commit a repository delivers, and the MS-REF check that says how
-- it was determined.
--
-- When the report cites a tag or commit that the repository has, that is
-- the delivery. The check passes only if something the team cannot set
-- shows the commit was there by the time of the report; the date in the
-- commit itself can be set to anything.
--
-- When the report cites nothing usable, the review takes the head of the
-- default branch at the time of the report. That is a guess, and the
-- target is marked as one. If the repository has none of the tags and
-- commits the report cites, the check fails, unless they are all release
-- links, which MS-EVIDENCE fails.
--
-- A citation GitHub could not be read for may be the delivered one: the
-- check is then unverified and names it, and no branch head is guessed in
-- its place.
deliveredTarget :: Rules -> GitHub -> UTCTime -> Text -> [Text] -> Text -> [ReportComment] -> IO (Target, Check)
deliveredTarget rules gh reportAt repo reportLinks reportText reports = do
  let cited = citedRefs repo reportLinks reportText
  (unread, found) <- partitionEithers <$> mapM (lookupRef gh repo) cited
  let resolved = catMaybes found
  case chooseRef reportAt resolved of
    Just pick -> do
      shownByGitHub <- commitShownBeforeReport gh reportAt repo (resolvedSha pick)
      pure (citedTarget rules repo unread pick (shownByGitHub || reportNamesSha reports (resolvedSha pick)))
    Nothing
      | null unread -> guessedTarget rules repo cited resolved <$> headAtReport gh repo reportAt
      | otherwise -> pure (unreadTarget rules repo unread)

-- | Whether a report comment contains the commit's full hash. Nobody can
-- write a commit's hash before the commit exists, so a report that
-- contains it shows the commit was there when the report was last changed.
reportNamesSha :: [ReportComment] -> Text -> Bool
reportNamesSha reports sha =
  not (T.null sha) && any (matches pattern . reportBody) reports
  where
    pattern = regexI ("(^|[^0-9a-f])" <> sha <> "($|[^0-9a-f])")

-- | The target and check for a citation the repository has. The flag says
-- whether something other than the commit's own date shows it was there
-- by the time of the report. A citation GitHub could not be read for may
-- be a later delivery, so the check is then unverified.
citedTarget :: Rules -> Text -> [(CitedRef, Text)] -> ResolvedRef -> Bool -> (Target, Check)
citedTarget rules repo unread pick shown =
  ( Target
      { targetRepo = repo
      , targetSha = sha
      , targetHow = how <> " named in the delivery report"
      , targetGuessed = False
      , targetBeforeReport = shown
      }
  , check rules "MS-REF" (if shown && null unread then Pass else Unverified) repo (how <> " of " <> repo <> " is commit " <> T.take 12 sha <> evidence <> later)
  )
  where
    sha = resolvedSha pick
    how = citedRefHow (resolvedCited pick)
    evidence
      | shown = ", and GitHub's own records show it was there when the report was posted."
      | otherwise = ", and only the date its committer set shows it was there before the report, which anyone can set."
    later
      | null unread = ""
      | otherwise = " The delivery report also names " <> notLookedUp repo unread "a later version may be the delivered one"

-- | The target and check when no citation fixes the code and GitHub could
-- not be read for one of them. That one may be the delivered version, so
-- no commit is taken in its place.
unreadTarget :: Rules -> Text -> [(CitedRef, Text)] -> (Target, Check)
unreadTarget rules repo unread =
  ( Target
      { targetRepo = repo
      , targetSha = ""
      , targetHow = "the delivered version could not be looked up"
      , targetGuessed = False
      , targetBeforeReport = False
      }
  , check rules "MS-REF" Unverified repo ("The delivery report names " <> notLookedUp repo unread "the delivered version is not known and its code was not checked")
  )

-- | The citations GitHub could not be read for, what follows from that,
-- and why the first one could not be read.
notLookedUp :: Text -> [(CitedRef, Text)] -> Text -> Text
notLookedUp repo unread consequence =
  sentenceList (map (citedRefHow . fst) unread)
    <> ", which could not be looked up in "
    <> repo
    <> ", so "
    <> consequence
    <> ": "
    <> maybe "" snd (listToMaybe unread)

-- | The target and check when no citation fixes the code: the head of the
-- default branch at the time of the report, if it could be read, and
-- whether GitHub's record of pushes shows it was the head then. A push is a
-- time GitHub records, so it shows the commit was there by the report; the
-- date its committer set shows nothing.
--
-- The check fails when the report cites tags or commits and the
-- repository has none of them, which no guess changes; its words then say
-- only that, and the evidence check quotes them. A release link to a tag
-- the repository lacks is a link that does not open, which MS-EVIDENCE
-- fails, so the check neither fails on such links alone nor names them
-- when it fails. When no commit of the repository could be read either,
-- GitHub may not show the repository at all, so the check is unverified.
guessedTarget :: Rules -> Text -> [CitedRef] -> [ResolvedRef] -> Maybe (Text, Bool) -> (Target, Check)
guessedTarget rules repo cited resolved = \case
  Nothing ->
    ( guess "" "no commit before the report could be read" False
    , check rules "MS-REF" Unverified repo "No commit of the repository before the delivery report could be read."
    )
  Just (sha, pushed) ->
    let how = if pushed then "head of the default branch at the delivery report" else "last commit its committer dated before the delivery report"
     in ( guess sha how pushed
        , if absent
            then (check rules "MS-REF" Fail repo (whyGuessed repo answered resolved)){checkCode = Just Absent}
            else check rules "MS-REF" Unverified repo (why <> " Checks use the " <> how <> ", " <> T.take 12 sha <> ".")
        )
  where
    why = whyGuessed repo cited resolved
    -- the citations the check answers for: all but release links
    answered = [ref | ref <- cited, not ("release " `T.isPrefixOf` citedRefHow ref)]
    -- the repository has none of the tags and commits the report cites,
    -- and the check answers for one of them
    absent = null resolved && not (null answered)
    guess sha how shown =
      Target
        { targetRepo = repo
        , targetSha = sha
        , targetHow = how
        , targetGuessed = True
        , targetBeforeReport = shown
        }

-- | Why the report's citations do not fix the delivered code: there are
-- none, the repository has none of them, or the commits they name were
-- made after the report.
whyGuessed :: Text -> [CitedRef] -> [ResolvedRef] -> Text
whyGuessed repo cited resolved
  | null cited =
      "The delivery report names no tag or commit for " <> repo <> ", so the delivered version is not fixed."
  | null resolved =
      "The delivery report names " <> sentenceList (map citedRefHow cited) <> ", which " <> repo <> " does not have."
  | otherwise =
      "The delivery report names "
        <> sentenceList (map (citedRefHow . resolvedCited) resolved)
        <> ", but the commit there was made after the report."
