-- | The commit a repository delivers: which tag or commit the report
-- names, and whether GitHub's own times show it was there when the report
-- was posted. The pure part chooses among the ones GitHub resolved; the
-- reads are thin.
module Dfreview.Checks.Delivered
  ( -- * What the report cites
    CitedRef (..)
  , linkCitations
  , pathCitations
  , SectionVersion
  , sectionVersions
  , citedRefs
  , versionsWithoutV
  , unlinkedVersions
  , publishedVersions
  , statedRefs

    -- * The choice among the ones GitHub has
  , ResolvedRef (..)
  , noSuchRef
  , chooseRef
  , foundCited

    -- * The target
  , deliveredTarget
  , citedTarget
  , unreadTarget
  , BranchHead (..)
  , guessedTarget
  , whyGuessed
  , targetBeforeReport
  , SuitePage
  , suiteBeforeReport
  , PushAnswer
  , pushedHead
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (partitionEithers)
import Data.List (sortOn)
import Data.Maybe (catMaybes, isNothing, listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime)
import Dfreview.Checks.Url (linksInto, repoOf)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.GitHub (GhError (..), GitHub (..), describeError, ghGet, logUnread)
import Dfreview.Markdown (Heading (..), Link (..), headings, links)
import Dfreview.Regex (Regex, allCaptures, matches, regex, regexI)
import Dfreview.Text (day, sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), reportNames)
import Dfreview.Types.Milestone (ReportComment (..), Target (..))

-- | A tag or commit the report names, and how the report says it:
-- @release v1.2.0@, @commit abc012345678@, @tag v1.2.0@, or @version 1.2.0@
-- for a version it states with no leading v.
data CitedRef = CitedRef
  { citedRefName :: Text
  , citedRefHow :: Text
  }
  deriving stock (Eq, Ord, Show)

-- | A citation: the name of a tag or commit, and how the report says it.
citation :: Text -> Text -> CitedRef
citation name how = CitedRef{citedRefName = name, citedRefHow = how}

-- | The citation of a link to a release's page or to one of its files.
releaseCitation :: Text -> CitedRef
releaseCitation tag = citation tag ("release " <> tag)

-- | Whether a citation is one of a link to a release.
isRelease :: CitedRef -> Bool
isRelease ref = ref == releaseCitation (citedRefName ref)

-- | The citation of a commit by its hash, short or full, of which the words
-- give the first twelve characters.
commitCitation :: Text -> CitedRef
commitCitation sha = citation sha ("commit " <> T.take 12 sha)

-- | Whether a citation is one of a commit by its hash.
isCommit :: CitedRef -> Bool
isCommit ref = ref == commitCitation (citedRefName ref)

-- | Citations as one sentence names them, each once: a version is looked up
-- with a leading v and without, and a commit can be cited by a short and by
-- its full hash.
namedOnce :: [CitedRef] -> Text
namedOnce = sentenceList . nubOrd . map citedRefHow

-- | What a report's link cites: a release's page or one of its files, by
-- the release's tag; a commit, or a file or a folder at one, by its sha;
-- a file or a folder at a version, by the tag's name.
linkCitations :: Text -> [CitedRef]
linkCitations = maybe [] pathCitations . T.stripPrefix "https://github.com/"

-- | What a link cites, read from the part of its address after the host.
pathCitations :: Text -> [CitedRef]
pathCitations path = concat [tagOf, commitOf, treeOf, versionOf]
  where
    tagOf = map releaseCitation (firstGroup releaseTag)
    commitOf = map commitCitation (firstGroup commitSha)
    treeOf = map commitCitation (firstGroup treeSha)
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

-- | The versions written in the report's own words, as @v1.2.3@, at a
-- sentence's end too. One after a product's name ('productName'), as in
-- @Canton v3.5.7@, is that product's.
textVersions :: Text -> [Text]
textVersions = versionsOf versionWithV

-- | A version with a leading v, and its pre-release and build, as in
-- @v1.2.3-rc.1@. After a dot these hold only a number: a letter there is a
-- file name's, as in @v1.2.3-linux.tar.gz@. The @++@ keeps every hyphen
-- inside a part with it: a long file name can be split at its hyphens in
-- more ways than PCRE tries before it gives up.
versionWithV :: Regex
versionWithV = regex (versionPattern "v[0-9]+\\.[0-9]+\\.[0-9]+(?:[-+][\\w-]++(?:\\.[0-9]+)*)*")

-- | The versions a pattern ('versionPattern') finds in a text, but not the
-- ones after a product's name.
versionsOf :: Regex -> Text -> [Text]
versionsOf pattern text = [version | [named, version] <- allCaptures pattern text, T.null named]

-- | Whether one of a part's links goes into the repository.
linksRepo :: Text -> [Text] -> Bool
linksRepo repo = not . null . linksInto repo

-- | A version in the report's words, and the addresses of the links in its
-- section, from a heading to the next.
data SectionVersion = SectionVersion
  { sectionVersion :: Text
  , sectionLinks :: [Text]
  }

-- | The versions in the report's words.
sectionVersions :: Text -> [SectionVersion]
sectionVersions reportText =
  [ SectionVersion{sectionVersion = version, sectionLinks = linked}
  | (section, linked) <- cutBefore (map headingLine (headings reportText)) reportText
  , version <- textVersions section
  ]

-- | The tags and commits a report names for a repository: the ones its
-- links into the repository give first (a link fixes the code; a name in
-- the words may be another repository's), then the versions of the text
-- in each section that links the repository, from a heading to the next.
-- Each once, first spelling kept.
citedRefs :: Text -> [Text] -> [SectionVersion] -> [CitedRef]
citedRefs repo reportLinks versions = nubOrdOn citedRefName (linkCitationsOf <> textCitationsOf)
  where
    linkCitationsOf = concatMap linkCitations (linksInto repo reportLinks)
    textCitationsOf = [citation v ("tag " <> v) | SectionVersion v linked <- versions, linksRepo repo linked]

-- | The tags the versions that the report's words cite for a repository
-- may also be, given what the report cites for it ('citedRefs'): each
-- without its leading v, with the citation's words. A version a release
-- link cites too is the tag the link names, so it is left out.
versionsWithoutV :: Text -> [SectionVersion] -> [CitedRef] -> [CitedRef]
versionsWithoutV repo versions cited =
  [citation (T.drop 1 (citedRefName ref)) (citedRefHow ref) | ref <- citedRefs repo [] versions, ref `elem` cited]

-- | The tags a version of the report's words may be, with the v and
-- without, in each section that links no repository, from a heading to
-- the next: such a version, as in "all repositories are tagged v1.0.0",
-- may be any repository's.
unlinkedVersions :: [SectionVersion] -> [CitedRef]
unlinkedVersions versions =
  nubOrd
    [ citation name ("tag " <> version)
    | SectionVersion version linked <- versions
    , all (isNothing . repoOf) linked
    , name <- [version, T.drop 1 version]
    ]

-- | The tags a version the report states for a repository may be, with a
-- leading v and without: a version written with none, as @0.4.0@ in
-- "three libraries are published to npm (0.4.0)", in a paragraph that
-- links the repository and says something is published, released or
-- tagged. A version in another paragraph may be another repository's, and
-- one after a product's name ('productName'), as in @Canton 3.5.7@, is
-- that product's.
publishedVersions :: Text -> Text -> [CitedRef]
publishedVersions repo reportText =
  nubOrd
    [ citation name ("version " <> version)
    | (paragraph, linked) <- cutBefore blankLines reportText
    , linksRepo repo linked
    , matches statedWord paragraph
    , version <- versionsOf bareVersion paragraph
    , name <- ["v" <> version, version]
    ]
  where
    blankLines = [n | (n, line) <- zip [1 ..] (T.lines reportText), T.null (T.strip line)]

-- | The tags to look up besides the ones the report cites for a
-- repository, each name once: a cited version without its leading v, then a
-- version the report states for the repository, then one that may be any
-- repository's. The first comes before the others, so that a tag they give
-- too keeps the citation's words, which 'foundCited' goes by.
statedRefs :: Text -> Text -> [SectionVersion] -> [CitedRef] -> [CitedRef]
statedRefs repo reportText versions cited = nubOrdOn citedRefName (filter notCited stated)
  where
    notCited ref = citedRefName ref `notElem` citedNames
    citedNames = map citedRefName cited
    stated =
      versionsWithoutV repo versions cited
        <> publishedVersions repo reportText
        <> unlinkedVersions versions

-- | A word that says a version is out: published, released or tagged.
statedWord :: Regex
statedWord = regexI "\\b(?:published|released|tagged)\\b"

-- | A version with no leading v. A pre-release, as in @0.4.0-beta.1@, does
-- not count.
bareVersion :: Regex
bareVersion = regex (versionPattern "[0-9]+\\.[0-9]+\\.[0-9]+")

-- | The pattern of a version in the report's words. Its groups are the
-- product's name the version follows, if any ('productName'), and the
-- version. What stands around the version keeps an address, a package
-- version, a file name or a longer number from counting.
versionPattern :: Text -> Text
versionPattern version = productName <> "?(?<![\\w.@/-])(" <> version <> ")(?![\\w-]|\\.[0-9a-zA-Z])"

-- | The word right before a version, with the blanks after it, in a group
-- when it is a product's name: a word that starts with a capital inside a
-- sentence, as @Canton@ in @run against Canton 3.5.7@. The first word of a
-- line, whatever marks stand before it (those of a heading, a list item, a
-- ticked box, a quote, bold text or a table row), and the one after a full
-- stop, an exclamation mark or a question mark and a blank, whatever marks
-- stand right before it, may be any word, as @Version@ in @Version 0.4.0 is
-- published@, so they are no name.
productName :: Text
productName = "(?:(?:" <> opening <> ")" <> word <> "|((?<![\\w.-])[.-]*" <> word <> "))"
  where
    -- a name starts where its word does, after any hyphens and dots, and the
    -- marks stay on the word's line, so a long word and a run of lines with
    -- only marks are read once
    opening = "^(?:[^\\w\\n]|\\d+[.)]|[xX]\\])*|[.!?]\\s+[^\\w\\s]*"
    word = "\\p{Lu}[\\w.-]*\\s+"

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
      , [linkUrl link | link <- found, let line = linkLine link, line >= from, line <= to]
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
chooseRef reportAt = newestBy reportAt (Just . resolvedCommitterAt)

-- | The newest of the things that were made by the time of the report
-- ('madeBy'), given how to read when each was made.
newestBy :: UTCTime -> (a -> Maybe UTCTime) -> [a] -> Maybe a
newestBy reportAt madeAt =
  listToMaybe . sortOn (Down . madeAt) . filter (madeBy reportAt . madeAt)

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

-- | The head of the default branch at the report.
data BranchHead = BranchHead
  { headSha :: Text
  , headPushed :: Bool
  -- ^ GitHub's record of pushes says so. Where the record does not reach
  -- back to the report or could not be read, this is the one commit GitHub
  -- lists up to then, which goes by the date its committer set.
  , headReportAt :: UTCTime
  -- ^ When the report was posted or last edited.
  }
  deriving stock (Eq, Show)

-- | The head of the default branch at the report. 'Nothing' when GitHub
-- lists no commit up to then, or when its list could not be read, and then
-- the log says why.
headAtReport :: GitHub -> Text -> UTCTime -> IO (Maybe BranchHead)
headAtReport gh repo reportAt = do
  pushes <- branchPushes gh repo
  case pushedHead reportAt pushes of
    Just sha -> pure (Just BranchHead{headSha = sha, headPushed = True, headReportAt = reportAt})
    Nothing -> do
      answer <- ghGet gh ("repos/" <> repo <> "/commits?until=" <> isoOf reportAt <> "&per_page=1")
      case answer of
        Right (commit : _) -> pure (Just BranchHead{headSha = commitAnswerSha commit, headPushed = False, headReportAt = reportAt})
        Right [] -> pure Nothing
        Left err ->
          Nothing <$ logUnread ("the commits of " <> repo <> " up to the report") "none is taken as delivered" err

-- | What the default branch held at the report, by GitHub's record of
-- pushes to it: what the last push by then left there. 'Nothing' when the
-- record holds no push made by then.
pushedHead :: UTCTime -> [PushAnswer] -> Maybe Text
pushedHead reportAt = fmap pushAfter . newestBy reportAt pushAt

-- | Whether a time the team cannot set shows the commit was in the
-- repository when the report was posted: a check suite GitHub created for
-- it, or a push that made it or held it. Only the committer's date is the
-- team's word, so it shows nothing.
commitShownBeforeReport :: GitHub -> UTCTime -> Text -> Text -> IO Bool
commitShownBeforeReport gh reportAt repo sha = do
  suites <-
    ghGet gh ("repos/" <> repo <> "/commits/" <> sha <> "/check-suites?per_page=100")
      :: IO (Either GhError SuitePage)
  suitesShown <- case suites of
    Right page -> pure (suiteBeforeReport reportAt page)
    Left err ->
      False <$ logUnread ("the check suites of commit " <> T.take 12 sha <> " of " <> repo) "the review does without them" err
  if suitesShown
    then pure True
    else pushShows gh repo sha reportAt

-- | Whether GitHub created one of the commit's check suites by the time
-- of the report.
suiteBeforeReport :: UTCTime -> SuitePage -> Bool
suiteBeforeReport reportAt (SuitePage suites) = any (madeBy reportAt . suiteCreatedAt) suites

-- | Whether something was made by the time of the report: there is a time
-- for it, and that time is not after the report.
madeBy :: UTCTime -> Maybe UTCTime -> Bool
madeBy reportAt = maybe False (<= reportAt)

-- | Whether GitHub's record of pushes to the default branch holds a push
-- of the commit before the report: one that made it the head.
pushShows :: GitHub -> Text -> Text -> UTCTime -> IO Bool
pushShows gh repo sha reportAt = any (\p -> pushAfter p == sha && madeBy reportAt (pushAt p)) <$> branchPushes gh repo

-- | GitHub's record of the newest pushes to the default branch, at most
-- 100; none when it could not be read, and then the log says why.
branchPushes :: GitHub -> Text -> IO [PushAnswer]
branchPushes gh repo = do
  branch <- defaultBranch gh repo
  answer <- either (pure . Left) pushesTo branch
  case answer of
    Right pushes -> pure pushes
    Left err ->
      [] <$ logUnread ("GitHub's record of pushes to " <> repo) "the review does without it" err
  where
    pushesTo name = ghGet gh ("repos/" <> repo <> "/activity?ref=refs%2Fheads%2F" <> name <> "&per_page=100")

defaultBranch :: GitHub -> Text -> IO (Either GhError Text)
defaultBranch gh repo = fmap repoDefaultBranch <$> ghGet gh ("repos/" <> repo)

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
-- A version the report states with no leading v ('publishedVersions') is
-- looked up as a tag too, and fixes the code as a citation does. It names
-- no tag, so the check does not fail when the repository has none for it.
-- The same holds for a version of a section that links no repository
-- ('unlinkedVersions'), which is looked up for every repository, as it
-- may be any one's.
-- A version the report's words cite is looked up without its leading v
-- too ('versionsWithoutV') and stands for the citation, so the check fails
-- only when the repository has the tag in neither spelling.
--
-- A citation GitHub could not be read for may be the delivered one: the
-- check is then unverified and names it, and no branch head is guessed in
-- its place.
deliveredTarget :: Rules -> GitHub -> UTCTime -> Text -> [Text] -> Text -> [ReportComment] -> IO (Target, Check)
deliveredTarget rules gh reportAt repo reportLinks reportText reports = do
  let versions = sectionVersions reportText
      cited = citedRefs repo reportLinks versions
      stated = statedRefs repo reportText versions cited
  (unread, found) <- partitionEithers <$> mapM (lookupRef gh repo) (cited <> stated)
  let resolved = catMaybes found
  case chooseRef reportAt resolved of
    Just pick -> do
      let sha = resolvedSha pick
      shown <- if reportNamesSha reports sha then pure True else commitShownBeforeReport gh reportAt repo sha
      pure (citedTarget rules repo unread pick shown)
    Nothing
      | null unread -> guessedTarget rules repo cited (foundCited cited resolved) <$> headAtReport gh repo reportAt
      | otherwise -> pure (unreadTarget rules repo unread)

-- | The citations the repository has. A tag found without its leading v has
-- the citation's words and stands for it, and a version the report only
-- states ('publishedVersions') does not count.
foundCited :: [CitedRef] -> [ResolvedRef] -> [ResolvedRef]
foundCited cited = filter ((`elem` map citedRefHow cited) . citedRefHow . resolvedCited)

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
      , targetHow = chosen
      , targetGuessed = False
      , targetBeforeReport = shown
      }
  , check rules "MS-REF" (if shown && null unread then Pass else Unverified) repo (named <> evidence <> later)
  )
  where
    sha = resolvedSha pick
    cited = resolvedCited pick
    how = citedRefHow cited
    commit = citedRefHow (commitCitation sha)
    inReport = "named in the delivery report"
    -- the words of a citation by hash would say the commit a second time
    (chosen, named)
      | isCommit cited = (inReport, reportNames (commit <> " of " <> repo))
      | otherwise = (how <> " " <> inReport, how <> " of " <> repo <> " is " <> commit)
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
  , check rules "MS-REF" Unverified repo $
      reportNames (notLookedUp repo unread "the delivered version is not known and its code was not checked")
  )

-- | The citations GitHub could not be read for, each named once (a version
-- is tried with a leading v and without), what follows from that, and why
-- the first one could not be read.
notLookedUp :: Text -> [(CitedRef, Text)] -> Text -> Text
notLookedUp repo unread consequence =
  namedOnce (map fst unread)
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
-- date its committer set shows nothing. The words on the commit give the day
-- of the report, the last one of a report posted in parts or edited.
--
-- The check fails when the report cites tags or commits and the
-- repository has none of them, which no guess changes; its words then say
-- only that, and the evidence check quotes them. A release link to a tag
-- the repository lacks is a link that does not open, which MS-EVIDENCE
-- fails, so the check neither fails on such links alone nor names them
-- when it fails. When no commit of the repository could be read either,
-- GitHub may not show the repository at all, so the check is unverified.
guessedTarget :: Rules -> Text -> [CitedRef] -> [ResolvedRef] -> Maybe BranchHead -> (Target, Check)
guessedTarget rules repo cited resolved = \case
  Nothing ->
    ( guess "" "no commit before the report could be read" False
    , check rules "MS-REF" Unverified repo "No commit of the repository before the delivery report could be read."
    )
  Just BranchHead{headSha = sha, headPushed = pushed, headReportAt = reportAt} ->
    let report = "the latest delivery report of " <> day reportAt
        how =
          if pushed
            then "head of the default branch at " <> report
            else "last commit its committer dated before " <> report
     in ( guess sha how pushed
        , if absent
            then (check rules "MS-REF" Fail repo (whyGuessed repo answered resolved)){checkCode = Just Absent}
            else check rules "MS-REF" Unverified repo (why <> " Checks use the " <> how <> ", " <> T.take 12 sha <> ".")
        )
  where
    why = whyGuessed repo cited resolved
    -- the citations the check answers for: all but release links
    answered = filter (not . isRelease) cited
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
      reportNames ("no tag or commit for " <> repo <> ", so the delivered version is not fixed.")
  | null resolved =
      reportNames (namedOnce cited <> ", which " <> repo <> " does not have.")
  | otherwise =
      reportNames (namedOnce (map resolvedCited resolved) <> ", but the commit there was made after the report.")
