-- | The commit a repository delivers: which tag or commit the report
-- names, and what shows that it was there by the report's last change. The
-- pure part chooses among the ones GitHub resolved; the reads are thin.
module Dfreview.Checks.Delivered
  ( -- * What the report cites
    CitedRef (..)
  , linkCitations
  , pathCitations
  , treeVersion
  , Section
  , sectionsOf
  , citedRefs
  , versionsWithoutV
  , unlinkedVersions
  , publishedVersions
  , taggedNames
  , taggedName
  , statedRefs

    -- * The choice among the ones GitHub has
  , ResolvedRef (..)
  , noSuchRef
  , chooseRef
  , foundCited

    -- * The target
  , deliveredTarget
  , ShownBy (..)
  , citedTarget
  , unreadTarget
  , GuessedBranch (..)
  , BranchHead (..)
  , headAtReport
  , guessedTarget
  , nameRelease
  , whyGuessed
  , targetBeforeReport
  , SuitePage
  , suiteBeforeReport
  , PushAnswer
  , pushShows
  , pushedHead
  , pushesTo
  , branchAt
  ) where

import Control.Monad (guard)
import Data.Aeson (FromJSON (..), withObject, (.:), (.:?))
import Data.Char (isAlpha)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (fromRight, partitionEithers)
import Data.List (sortOn)
import Data.Maybe (catMaybes, isJust, isNothing, listToMaybe, maybeToList)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, defaultTimeLocale, formatTime)
import Dfreview.Checks.Input (targetUrl)
import Dfreview.Checks.Refs (linkedBranch)
import Dfreview.Checks.Url (isHash, linksInto, linksRepo, repoOf)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.GitHub (ComparisonStatus (..), GhError (..), GitHub (..), comparisonStatusPath, describeError, ghGet, ghGetUntil, logUnread)
import Dfreview.Http (escapedPart)
import Dfreview.Markdown (Heading (..), Link (..), headings, links)
import Dfreview.Regex (Regex, allCaptures, capture, matches, regex, regexI)
import Dfreview.Text (day, sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), reportNames)
import Dfreview.Types.Milestone (NamedCommit (..), ReportComment (..), Target (..))
import Dfreview.Verify.Sources (Release (..), publishedReleases)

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

-- | The citation of a tag by its name.
tagCitation :: Text -> CitedRef
tagCitation tag = citation tag ("tag " <> tag)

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
    tagOf = map releaseCitation (firstGroup linkedRelease)
    commitOf = map commitCitation (firstGroup commitSha)
    treeOf = map commitCitation (firstGroup treeSha)
    versionOf = map tagCitation (firstGroup treeTag)
    firstGroup pattern = maybeToList (capture pattern path)

linkedRelease :: Regex
linkedRelease = regex "^[^/]+/[^/]+/releases/(?:tag|download)/([^/#?]+)"

commitSha :: Regex
commitSha = regex "^[^/]+/[^/]+/commit/([0-9a-f]{7,40})"

treeSha :: Regex
treeSha = regex "^[^/]+/[^/]+/(?:tree|blob)/([0-9a-f]{7,40})(?:[/#?]|$)"

treeTag :: Regex
treeTag = regex ("^[^/]+/[^/]+/(?:tree|blob)/(" <> treeVersion <> "[^/#?]*)")

-- | The version in the address of a tag's tree: two numbers or more, as in
-- @v1.2@ and @1.2.0@. A name such as @1.12.x@ is a branch's, and the @++@
-- keeps its @1.1@ from counting.
treeVersion :: Text
treeVersion = "v?[0-9]+\\.[0-9]++(?!\\.[xX])"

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

-- | What a report names in one of its sections, from a heading to the next.
data Section = Section
  { sectionVersions :: [Text]
  -- ^ The versions in its words ('textVersions').
  , sectionTagged :: [CitedRef]
  -- ^ What it names right after a word such as release ('taggedIn').
  , sectionLinks :: [Text]
  -- ^ The addresses of the links in it.
  }

-- | The sections of a report, cut before each heading.
sectionsOf :: Text -> [Section]
sectionsOf reportText =
  [ Section{sectionVersions = textVersions section, sectionTagged = taggedIn section, sectionLinks = linked}
  | (section, linked) <- cutBefore (map headingLine (headings reportText)) reportText
  ]

-- | The sections with a link into the repository.
sectionsLinking :: Text -> [Section] -> [Section]
sectionsLinking repo = filter (linksRepo repo . sectionLinks)

-- | The tags a version of the report's words may be, with a leading v and
-- without.
versionTags :: Text -> [CitedRef]
versionTags version = case T.stripPrefix "v" version of
  Just bare -> spelled "tag " bare
  Nothing -> spelled "version " version
  where
    spelled kind bare = [citation name (kind <> version) | name <- ["v" <> bare, bare]]

-- | The tags and commits a report names for a repository: the ones its
-- links into the repository give first (a link fixes the code; a name in
-- the words may be another repository's), then the versions of the text
-- in each section that links the repository, from a heading to the next.
-- Each once, first spelling kept.
citedRefs :: Text -> [Text] -> [Section] -> [CitedRef]
citedRefs repo reportLinks sections = nubOrdOn citedRefName (linkCitationsOf <> textCitationsOf)
  where
    linkCitationsOf = concatMap linkCitations (linksInto repo reportLinks)
    textCitationsOf = map tagCitation (concatMap sectionVersions (sectionsLinking repo sections))

-- | The tags the versions that the report's words cite for a repository
-- may also be, given what the report cites for it ('citedRefs'): each
-- without its leading v, with the citation's words. A version a release
-- link cites too is the tag the link names, so it is left out.
versionsWithoutV :: Text -> [Section] -> [CitedRef] -> [CitedRef]
versionsWithoutV repo sections cited =
  [citation (T.drop 1 (citedRefName ref)) (citedRefHow ref) | ref <- citedRefs repo [] sections, ref `elem` cited]

-- | The tags a version of the report's words may be, with the v and
-- without, in each section that links no repository, from a heading to
-- the next: such a version, as in "all repositories are tagged v1.0.0",
-- may be any repository's.
unlinkedVersions :: [Section] -> [CitedRef]
unlinkedVersions sections =
  nubOrd
    [ ref
    | section <- sections
    , all (isNothing . repoOf) (sectionLinks section)
    , version <- sectionVersions section
    , ref <- versionTags version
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
    [ ref
    | (paragraph, linked) <- cutBefore blankLines reportText
    , linksRepo repo linked
    , matches statedWord paragraph
    , version <- versionsOf bareVersion paragraph
    , ref <- versionTags version
    ]
  where
    blankLines = [n | (n, line) <- zip [1 ..] (T.lines reportText), T.null (T.strip line)]

-- | The tags to look up besides the ones the report cites for a
-- repository, each name once: a cited version without its leading v, then a
-- version or a name the report states for the repository, then a version
-- that may be any repository's. The first comes before the others, so that a
-- tag they give too keeps the citation's words, which 'foundCited' goes by.
statedRefs :: Text -> Text -> [Section] -> [CitedRef] -> [CitedRef]
statedRefs repo reportText sections cited = nubOrdOn citedRefName (filter notCited stated)
  where
    notCited ref = citedRefName ref `notElem` citedNames
    citedNames = map citedRefName cited
    stated =
      versionsWithoutV repo sections cited
        <> publishedVersions repo reportText
        <> taggedNames repo sections
        <> unlinkedVersions sections

-- | A word that says a version is out: published, released or tagged.
statedWord :: Regex
statedWord = regexI "\\b(?:published|released|tagged)\\b"

-- | A version with no leading v. A pre-release, as in @0.4.0-beta.1@, does
-- not count.
bareVersion :: Regex
bareVersion = regex (versionPattern "[0-9]+\\.[0-9]+\\.[0-9]+")

-- | The pattern of a version in the report's words. Its groups are the
-- product's name the version follows, if any ('productName'), and the
-- version.
versionPattern :: Text -> Text
versionPattern version = productName <> "?" <> versionAlone version

-- | A version, in a group. What stands around it keeps an address, a
-- package version, a file name or a longer number from counting.
versionAlone :: Text -> Text
versionAlone version = "(?<![\\w.@/-])(" <> version <> ")(?![\\w-]|\\.[0-9a-zA-Z])"

-- | The tags a report may name for a repository right after a form of the
-- words tag and release ('taggedIn'), in each section that links it.
taggedNames :: Text -> [Section] -> [CitedRef]
taggedNames repo = concatMap sectionTagged . sectionsLinking repo

-- | The tags a text may name right after a form of the words tag and
-- release: a version of two numbers, as in "Release 1.2", or of three with
-- no leading v ('textVersions' takes those with one), and a name in code
-- that holds a digit, as @sdk-2026-11@. A name with none, as @main@, is
-- more often a branch's.
taggedIn :: Text -> [CitedRef]
taggedIn text =
  [ ref
  | [version, name] <- allCaptures taggedName text
  , ref <- if T.null name then versionTags version else [inCode name]
  ]
  where
    -- a hash with no letter may be a date
    inCode name
      | isHash 7 name && T.any isAlpha name = commitCitation name
      | otherwise = tagCitation name

-- | A form of the words tag and release, also with "as" or "version" after
-- it, and what it names, whatever marks and blanks stand between: a version
-- or a name in code, each in its group. Each of a list is named, until a
-- word other than "and" comes: @\\G@ is where the last match ended.
taggedName :: Regex
taggedName =
  regex ("(?:" <> tagWord <> "|" <> nextInList <> ")[^\\w`]*(?:`?" <> version <> "|" <> nameInCode <> ")")
  where
    tagWord = "(?i:\\b(?:tag(?:s|ged)?|release[sd]?)\\b(?:[^\\w`]+(?:as|version)\\b)*)"
    nextInList = "\\G(?!\\A)`?(?:[^\\w`]+and\\b)?"
    version = versionAlone "(?:v?[0-9]+|[0-9]+\\.[0-9]+)\\.[0-9]+"
    nameInCode = "`(?=[^`]*[0-9])(@?[A-Za-z0-9]+(?:[._@/+-][A-Za-z0-9]+)*)`"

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

-- | The branch whose head stands for the delivery when no version is known.
data GuessedBranch
  = -- | The one that the report links.
    LinkedBranch Text
  | -- | The default one, by its name where GitHub gave it.
    DefaultBranch (Maybe Text)
  deriving stock (Eq, Show)

-- | The head of a branch at the report.
data BranchHead = BranchHead
  { headSha :: Text
  , headBranch :: GuessedBranch
  , headPushed :: Bool
  -- ^ GitHub's record of pushes says so. Where the record does not reach
  -- back to the report or could not be read, this is the one commit GitHub
  -- lists up to then, which goes by the date its committer set.
  , headShown :: Bool
  -- ^ A time the team cannot set shows the commit was there by the report:
  -- the push that made it the head, or a check suite GitHub created for it.
  , headReportAt :: UTCTime
  -- ^ When the report was posted or last edited.
  }
  deriving stock (Eq, Show)

-- | The head at the report of the branch that the report links, if it links
-- one, or else of the default branch. 'Nothing' when GitHub lists no commit up
-- to then, and GitHub's error, which the log has too, when its list could not
-- be read: 'GhNotFound' where GitHub does not show the repository.
headAtReport :: GitHub -> Text -> Maybe Text -> UTCTime -> IO (Either GhError (Maybe BranchHead))
headAtReport gh repo linked reportAt = do
  (branch, name) <- maybe (orDefault <$> defaultBranch gh repo) (\name -> pure (LinkedBranch name, name)) linked
  pushes <- fromRight [] <$> branchPushes gh repo name reportAt
  let headOf sha = BranchHead{headSha = sha, headBranch = branch, headPushed = True, headShown = True, headReportAt = reportAt}
  case pushedHead reportAt pushes of
    Just sha -> pure (Right (Just (headOf sha)))
    Nothing -> do
      answer <- ghGet gh ("repos/" <> repo <> "/commits?" <> foldMap ofBranch linked <> "until=" <> isoOf reportAt <> "&per_page=1")
      case answer of
        Right (commit : _) -> do
          let sha = commitAnswerSha commit
          shown <- suiteShows gh repo sha reportAt
          pure (Right (Just (headOf sha){headPushed = False, headShown = shown == Right True}))
        Right [] -> pure (Right Nothing)
        Left err ->
          Left err <$ logUnread ("the commits of " <> repo <> " up to the report") "the head of its branch then is not known" err
  where
    orDefault = either (const (DefaultBranch Nothing, "HEAD")) (\name -> (DefaultBranch (Just name), name))
    ofBranch name = "sha=" <> escapedPart name <> "&"

-- | What a branch held at the report, by GitHub's record of pushes to it:
-- what the last push by then left there. 'Nothing' when the record holds no
-- push made by then.
pushedHead :: UTCTime -> [PushAnswer] -> Maybe Text
pushedHead reportAt = fmap pushAfter . newestBy reportAt pushAt

-- | What a branch held at a time, by GitHub's record of pushes to it
-- ('pushesTo'), or why that is not known. 'Nothing' when GitHub records no
-- push to a branch of this name, as for a tag.
branchAt :: UTCTime -> Either GhError [PushAnswer] -> Either Text (Maybe Text)
branchAt time = \case
  Right [] -> Right Nothing
  Right pushes ->
    maybe (Left "GitHub's record of pushes does not reach back that far") (Right . Just) (pushedHead time pushes)
  Left err
    | noSuchRef err -> Right Nothing
    | otherwise -> Left (describeError err)

-- | What shows that a commit was in the repository by the report's last
-- change. The committer's date is the team's word, so it shows nothing.
data ShownBy
  = -- | The report holds the commit's full hash.
    FullHash
  | -- | GitHub created a check suite for it, or recorded a push that made it
    -- or held it.
    GitHubRecords

-- | 'GitHubRecords' when they show that the commit was there by the report's
-- last change. When neither the check suites nor the pushes show it and one
-- of the two could not be read, that is not known, and the error says why.
shownByGitHub :: GitHub -> UTCTime -> Text -> Text -> IO (Either GhError (Maybe ShownBy))
shownByGitHub gh reportAt repo sha = do
  checked <- suiteShows gh repo sha reportAt
  recorded <- if checked == Right True then pure checked else pushShows gh repo sha reportAt
  let known = if recorded == Right False then checked else recorded
  pure ((\shown -> if shown then Just GitHubRecords else Nothing) <$> known)

-- | Whether a check suite GitHub created for the commit shows it was in the
-- repository before the report, or why GitHub's list could not be read.
suiteShows :: GitHub -> Text -> Text -> UTCTime -> IO (Either GhError Bool)
suiteShows gh repo sha reportAt = do
  suites <- ghGet gh ("repos/" <> repo <> "/commits/" <> sha <> "/check-suites?per_page=100")
  case suites of
    Right page -> pure (Right (suiteBeforeReport reportAt page))
    Left err ->
      Left err <$ logUnread ("the check suites of commit " <> T.take 12 sha <> " of " <> repo) "the review does without them" err

-- | Whether GitHub created one of the commit's check suites by the time
-- of the report.
suiteBeforeReport :: UTCTime -> SuitePage -> Bool
suiteBeforeReport reportAt (SuitePage suites) = any (madeBy reportAt . suiteCreatedAt) suites

-- | Whether something was made by the time of the report: there is a time
-- for it, and that time is not after the report.
madeBy :: UTCTime -> Maybe UTCTime -> Bool
madeBy reportAt = maybe False (<= reportAt)

-- | Whether GitHub's record of pushes to the default branch shows the
-- commit there before the report: a push made it the head, or what the
-- last push by then left there ('pushedHead') is ahead of it; or why that
-- could not be read.
pushShows :: GitHub -> Text -> Text -> UTCTime -> IO (Either GhError Bool)
pushShows gh repo sha reportAt = do
  pushes <- branchPushes gh repo "HEAD" reportAt
  either (pure . Left) shownIn pushes
  where
    shownIn pushes
      | any (\p -> pushAfter p == sha && madeBy reportAt (pushAt p)) pushes = pure (Right True)
      | otherwise = maybe (pure (Right False)) aheadOfIt (pushedHead reportAt pushes)
    aheadOfIt tip = do
      answer <- ghGet gh (comparisonStatusPath repo sha tip)
      case answer of
        Right (Comparison status) -> pure (Right (status == Ahead))
        Left err
          -- GitHub's answer for two commits with no history in common
          | noSuchRef err -> pure (Right False)
          | otherwise -> Left err <$ logUnread question "the commit does not count as there by then" err
    question = "whether the last push to " <> repo <> " before the report holds commit " <> T.take 12 sha

-- | GitHub's record of the pushes to a branch, or to the default branch for
-- @HEAD@: the newest ones, back to the page with the last push made by a
-- time, or as far as 'pushPages' pages reach.
pushesTo :: GitHub -> Text -> Text -> UTCTime -> IO (Either GhError [PushAnswer])
pushesTo gh repo branch time = do
  named <- if branch == "HEAD" then defaultBranch gh repo else pure (Right branch)
  either (pure . Left) recordOf named
  where
    recordOf name =
      ghGetUntil gh pushPages (any (madeBy time . pushAt)) $
        "repos/" <> repo <> "/activity?ref=" <> escapedPart ("refs/heads/" <> name) <> "&per_page=100"

-- | The most pages of a record of pushes that are read, of 100 pushes each.
pushPages :: Int
pushPages = 10

-- | GitHub's record of the pushes to a branch, or to the default branch for
-- @HEAD@, back to the report ('pushesTo'). When it could not be read, the
-- log says why too.
branchPushes :: GitHub -> Text -> Text -> UTCTime -> IO (Either GhError [PushAnswer])
branchPushes gh repo branch reportAt = do
  answer <- pushesTo gh repo branch reportAt
  case answer of
    Right _ -> pure answer
    Left err ->
      answer <$ logUnread ("GitHub's record of pushes to " <> repo) "the review does without it" err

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

-- | GitHub's comparison of two commits: how the second stands to the first.
newtype Comparison = Comparison ComparisonStatus

instance FromJSON Comparison where
  parseJSON = withObject "comparison" $ \o -> Comparison <$> o .: "status"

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
-- commit itself can be set to anything. When nothing shows it and GitHub's
-- records of the commit could not all be read, the check says that.
--
-- When the report cites nothing usable, the review takes the head at the time
-- of the report of the branch that the report's links name ('linkedBranch'),
-- or else of the default branch. That is a guess, and the target is marked as
-- one. If the repository has none of the tags and commits the report cites,
-- the check fails, unless they are all release links, which MS-EVIDENCE
-- fails. A check that does not fail also names the newest release by then
-- ('nameRelease').
--
-- A version the report states with no leading v ('publishedVersions') is
-- looked up as a tag too, and fixes the code as a citation does. It names
-- no tag, so the check does not fail when the repository has none for it.
-- The same holds for what the report names after a word such as tagged
-- ('taggedNames'), and for a version of a section that links no repository
-- ('unlinkedVersions'), which is looked up for every repository, as it
-- may be any one's.
-- A version the report's words cite is looked up without its leading v
-- too ('versionsWithoutV') and stands for the citation, so the check fails
-- only when the repository has the tag in neither spelling.
--
-- A citation GitHub could not be read for may be the delivered one: the
-- check is then unverified and names it, and no branch head is guessed in
-- its place.
--
-- A repository that GitHub does not show has no commit. When the report links
-- it, it has no check here either, as the checks of its links say that GitHub
-- does not show it. One that only its site on GitHub Pages names has no such
-- links, and keeps its check.
deliveredTarget :: Rules -> GitHub -> UTCTime -> Text -> [Text] -> Text -> [ReportComment] -> IO (Target, Maybe Check)
deliveredTarget rules gh reportAt repo reportLinks reportText reports = do
  let sections = sectionsOf reportText
      cited = citedRefs repo reportLinks sections
      stated = statedRefs repo reportText sections cited
  (unread, found) <- partitionEithers <$> mapM (lookupRef gh repo) (cited <> stated)
  let resolved = catMaybes found
  linked <$> case chooseRef reportAt resolved of
    Just pick -> do
      let sha = resolvedSha pick
      shownBy <- if reportNamesSha reports sha then pure (Right (Just FullHash)) else shownByGitHub gh reportAt repo sha
      let (target, refCheck) = citedTarget rules repo unread pick shownBy
      pure (target{targetAlsoNamed = namedBeside sha resolved}, Just refCheck)
    Nothing
      | null unread -> do
          branch <- linkedBranch gh repo reportLinks
          branchHead <- headAtReport gh repo branch reportAt
          let (target, refCheck) = guessedTarget rules repo cited (foundCited cited resolved) (fromRight Nothing branchHead)
              shown = branchHead /= Left GhNotFound
          releases <- if shown && checkStatus refCheck /= Fail then releasesOf gh repo else pure []
          pure (target, nameRelease reportAt releases refCheck <$ guard (shown || not (linksRepo repo reportLinks)))
      | otherwise -> pure (Just <$> unreadTarget rules repo unread)
  where
    -- the check links the code that was taken as delivered
    linked (target, refCheck) = (target, (\c -> c{checkUrl = Just (targetUrl target)}) <$> refCheck)

-- | The other commits among the citations the repository has, each once, by
-- the first words the report has for it.
namedBeside :: Text -> [ResolvedRef] -> [NamedCommit]
namedBeside delivered resolved =
  [ NamedCommit{namedSha = sha, namedHow = citedRefHow (resolvedCited ref)}
  | ref <- nubOrdOn resolvedSha resolved
  , let sha = resolvedSha ref
  , sha /= delivered
  ]

-- | The citations the repository has. A tag found without its leading v has
-- the citation's words and stands for it, and what the report only states
-- ('publishedVersions', 'taggedNames') does not count.
foundCited :: [CitedRef] -> [ResolvedRef] -> [ResolvedRef]
foundCited cited = filter ((`elem` map citedRefHow cited) . citedRefHow . resolvedCited)

-- | The releases a repository has published. When GitHub's list of them could
-- not be read there are none here, and the log says why.
releasesOf :: GitHub -> Text -> IO [Release]
releasesOf gh repo = do
  answer <- publishedReleases gh repo
  case answer of
    Right releases -> pure releases
    Left err ->
      [] <$ logUnread ("the releases of " <> repo) "the check of its commit names none" err

-- | Whether a report comment contains the commit's full hash. Nobody can
-- write a commit's hash before the commit exists, so a report that
-- contains it shows the commit was there when the report was last changed.
reportNamesSha :: [ReportComment] -> Text -> Bool
reportNamesSha reports sha =
  not (T.null sha) && any (matches pattern . reportBody) reports
  where
    pattern = regexI ("(^|[^0-9a-f])" <> sha <> "($|[^0-9a-f])")

-- | The target and check for a citation the repository has, by what shows
-- that its commit was there by the report's last change, or by why GitHub's
-- records of it could not all be read. A citation GitHub could not be read
-- for may be a later delivery, so the check is then unverified. The other
-- commits the report names are left to 'deliveredTarget'.
citedTarget :: Rules -> Text -> [(CitedRef, Text)] -> ResolvedRef -> Either GhError (Maybe ShownBy) -> (Target, Check)
citedTarget rules repo unread pick shownBy =
  ( Target
      { targetRepo = repo
      , targetSha = sha
      , targetHow = chosen
      , targetGuessed = False
      , targetBeforeReport = shown
      , targetAlsoNamed = []
      }
  , check rules "MS-REF" (if shown && null unread then Pass else Unverified) repo (named <> evidence <> "." <> later)
  )
  where
    shown = either (const False) isJust shownBy
    sha = resolvedSha pick
    cited = resolvedCited pick
    how = citedRefHow cited
    commit = citedRefHow (commitCitation sha)
    inReport = "named in the delivery report"
    -- the words of a citation by hash would say the commit a second time
    (chosen, named)
      | isCommit cited = (inReport, reportNames (commit <> " of " <> repo))
      | otherwise = (how <> " " <> inReport, how <> " of " <> repo <> " is " <> commit)
    evidence = case shownBy of
      Right (Just FullHash) -> ", and the report holds its full hash, so " <> there
      Right (Just GitHubRecords) -> ", and GitHub's own records show " <> there
      Right Nothing -> ", but only the commit's own date, which anyone can set, shows " <> there
      Left err -> ", but the review could not read all of GitHub's records of it, so it is not known whether " <> there <> ": " <> describeError err
    there = "it was there by the report's last change"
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
      , targetAlsoNamed = []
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

-- | The target and check when no citation fixes the code: the head of a
-- branch at the time of the report, if it could be read, and whether
-- GitHub's record of pushes shows it was the head then, or a check
-- suite that the commit was there. The words on the commit give the day the
-- report was last changed. When the report cites nothing, the check's code
-- says so too, which the comment reads ("Dfreview.Post.Render.Criteria").
--
-- The check fails when the report cites tags or commits and the
-- repository has none of them, which no guess changes; its words then say
-- only that, and the evidence check quotes them. A release link to a tag
-- the repository lacks is a link that does not open, which MS-EVIDENCE
-- fails, so the check neither fails on such links alone nor names them
-- when it fails. When no commit of the repository could be read either, it
-- is not known what the repository has, so the check is unverified.
guessedTarget :: Rules -> Text -> [CitedRef] -> [ResolvedRef] -> Maybe BranchHead -> (Target, Check)
guessedTarget rules repo cited resolved = \case
  Nothing ->
    ( guess "" "no commit before the report could be read" False
    , check rules "MS-REF" Unverified repo "No commit of the repository before the delivery report could be read."
    )
  Just BranchHead{headSha = sha, headBranch = named, headPushed = pushed, headShown = shown, headReportAt = reportAt} ->
    let branch = case named of
          LinkedBranch name -> "the branch " <> name <> ", which the report links,"
          DefaultBranch name -> "the default branch" <> foldMap (" " <>) name
        lastChange = "the delivery report's last change on " <> day reportAt
        how =
          if pushed
            then "head of " <> branch <> " at " <> lastChange
            else "last commit of " <> branch <> " dated before " <> lastChange
     in ( guess sha how shown
        , if absent
            then (check rules "MS-REF" Fail repo (whyGuessed repo answered resolved)){checkCode = Just Absent}
            else (check rules "MS-REF" Unverified repo (why <> " Checks use the " <> how <> ", " <> T.take 12 sha <> ".")){checkCode = unnamed}
        )
  where
    why = whyGuessed repo cited resolved
    unnamed = if null cited then Just Unnamed else Nothing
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
        , targetAlsoNamed = []
        }

-- | The check of a commit the bot took as delivered, its words followed by
-- the newest release the repository had published by the report, if any.
nameRelease :: UTCTime -> [Release] -> Check -> Check
nameRelease reportAt releases refCheck =
  refCheck{checkDetail = checkDetail refCheck <> foldMap named (newestBy reportAt (Just . snd) published)}
  where
    published = [(tag, time) | Release{releaseTag = tag, releaseAt = Just time} <- releases]
    named (tag, time) = " The newest release by then is " <> tag <> ", published on " <> day time <> "."

-- | Why the report's citations do not fix the delivered code: there are
-- none, the repository has none of them, or the commits they name were
-- made after the report.
whyGuessed :: Text -> [CitedRef] -> [ResolvedRef] -> Text
whyGuessed repo cited resolved
  | null cited =
      reportNames ("no tag or commit that " <> repo <> " had by the time of the report, so the delivered version is not known.")
  | null resolved =
      reportNames (namedOnce cited <> ", which " <> repo <> " does not have.")
  | otherwise =
      reportNames (namedOnce (map resolvedCited resolved) <> ", but the commit there was made after the report.")
