-- | MS-FILES, MS-LICENSE and MS-CI: the repository paths the delivery report
-- names, a license file and the project's own CI, at each delivered commit.
-- The three are reported together. A named document that no tree holds is
-- asked for at the deployments the report links, and a name that may be no
-- path is never missing.
module Dfreview.Checks.Files (fileChecks, pathChecks, looseChecks, heldByNone, servedAt, servedAnswer, askedNote, servedChecks, licenseChecks) where

import Control.Monad (forM, when)
import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (isLeft)
import Data.List (find, partition)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Checks.Attestations (isDelivered)
import Dfreview.Checks.Ci (ciChecks)
import Dfreview.Checks.Delivered (BranchHead (..), headAtReport)
import Dfreview.Checks.Input (CheckInput (..), allTreesRead, deliveredTrees, fileUrl, markGuess, reportText, unreadRepos)
import Dfreview.Checks.Paths (candidatePaths, libraryName, licenseFile, looseNames, mayBeBuilt, mayBeServed, pathInFiles)
import Dfreview.Checks.Url (dropScheme)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Evidence.Signals.Kinds (deploymentLinks)
import Dfreview.GitHub (GitHub, ghGet, logUnread)
import Dfreview.Http (Response (..), escapedPart, httpGet)
import Dfreview.Markdown (codeSpans, ownText)
import Dfreview.Page (answeredPage)
import Dfreview.Regex (Regex, firstMatch, matches, regex)
import Dfreview.Text (day, isAre, mentioned, plural, sentenceList, wasWere)
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..), Status (..), reportNames)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..), contextReportTime)
import Dfreview.Verify.Claims.Common (treeUrl)
import Network.URI (URI (..), escapeURIString, isAllowedInURI, nullURI, parseURI, relativeTo)

-- | The file, license and CI checks of the delivery. While a named path is
-- in none of the archives, GitHub's own lists of files are read too: at the
-- delivered commits, also for a folder or a pattern, then at the default
-- branches' heads at the report.
fileChecks :: CheckInput -> IO [Check]
fileChecks input = do
  listed <- whileMissing archives (named <> looseIn archives) (\target -> filesAt gh (targetRepo target) (targetSha target))
  let trees = archives <> listed
  later <- whileMissing trees named (laterFiles gh (contextReportTime context))
  let (added, others) = partition (\path -> heldBy later path && not (heldBy trees path)) named
      unread = unreadRepos later unresolved
      unheld = heldByNone unread trees
      (served, paths) = partition (\path -> mayBeServed path && unheld path) others
      (nowhere, loose) = partition unheld (looseIn trees)
      (asked, total) = servedAt (reportText context) served
  now <- getCurrentTime
  answers <- mapM (\url -> servedAnswer (map fst trees) url <$> httpGet (inputHttp input) url) asked
  ci <- ciChecks input
  pure $
    -- the folders and patterns first, as the check names eight paths at most
    pathChecks rules (loose <> paths) unread trees
      -- at a guessed commit they are marked, as another commit may hold the names
      <> map (markGuess trees) (looseChecks rules nowhere <> servedChecks rules served (map Left (askedNote now asked total) <> answers))
      <> laterChecks rules trees added
      <> licenseChecks rules archives
      <> ci
  where
    rules = inputRules input
    gh = inputGitHub input
    context = inputContext input
    unresolved = inputUnresolved input
    archives = deliveredTrees input
    spans = reportSpans input
    -- a library's name, such as Node.js, is a path only where an archive holds it
    named = [path | path <- candidatePaths spans, not (matches libraryName path) || heldBy archives path]
    -- the folders and patterns that start at a folder of one of these trees
    looseIn trees = looseNames (heldFiles trees) spans
    -- reads only while every tree was read and one of these names is in none
    whileMissing trees names list
      | allTreesRead trees unresolved && not (all (heldBy trees) names) =
          forM (contextTargets context) (\target -> (target,) <$> list target)
      | otherwise = pure []

-- | The files that GitHub lists at a commit, with the submodules, the
-- symbolic links and the files that its archive leaves out. 'Nothing' when
-- the list could not be read whole, and then the log says why.
filesAt :: GitHub -> Text -> Text -> IO (Maybe [FilePath])
filesAt gh repo sha = do
  answer <- ghGet gh ("repos/" <> repo <> "/git/trees/" <> sha <> "?recursive=1")
  case answer of
    Right (TreeAnswer files) -> pure (Just files)
    Left err ->
      Nothing <$ logUnread ("the list of all files of " <> repo <> " at " <> T.take 12 sha) "no path is reported missing" err

-- | GitHub's list of the files of a commit; one that it cut short is an
-- error.
newtype TreeAnswer = TreeAnswer [FilePath]

instance FromJSON TreeAnswer where
  parseJSON = withObject "tree" $ \o -> do
    truncated <- o .: "truncated"
    when truncated (fail "GitHub cut the list short")
    TreeAnswer <$> (o .: "tree" >>= mapM (.: "path"))

-- | The files of the default branch's head at the report, and none where
-- that head is the delivered commit, as it is for a guessed one. 'Nothing'
-- when the head is not known or its files could not be read.
laterFiles :: GitHub -> Maybe UTCTime -> Target -> IO (Maybe [FilePath])
laterFiles gh reportedAt target
  | targetGuessed target = pure (Just [])
  | otherwise = do
      branchHead <- maybe (pure Nothing) (headAtReport gh repo) reportedAt
      case headSha <$> branchHead of
        Nothing -> pure Nothing
        Just sha
          | sha == targetSha target -> pure (Just [])
          | otherwise -> filesAt gh repo sha
  where
    repo = targetRepo target

-- | The code spans of the report, where it names paths.
reportSpans :: CheckInput -> [Text]
reportSpans input =
  [ spanText
  | comment <- contextDelivery (inputContext input)
  , (_, spanText) <- codeSpans (ownText (reportBody comment))
  ]

-- | The paths named in the report, split into those a delivered tree holds
-- and those it does not. A path may be written with the repository name in
-- front; that prefix is not part of the path in the tree. While a delivered
-- tree could not be read, or the delivered commit of a repository is not
-- known, a path the others do not hold may be in it, so it is unverified
-- rather than missing. So is every path when no delivered repository was
-- identified, and a file that a build or an install may write ('mayBeBuilt').
-- GitHub's list of a commit's files is a tree beside the commit's archive.
pathChecks :: Rules -> [Text] -> [Text] -> [(Target, Maybe [FilePath])] -> [Check]
pathChecks rules named unresolved trees
  | null named = []
  | allTreesRead trees unresolved = passChecks <> failChecks <> builtChecks
  | otherwise = passChecks <> unreadChecks
  where
    unread = unreadRepos trees unresolved
    (found, notFound) = partition (heldBy trees) named
    (built, missing) = partition mayBeBuilt notFound
    -- the pass names the trees that hold a found path, not every tree
    passChecks =
      [ check rules "MS-FILES" Pass (plural (length found) "path") (mentioned found <> " found in " <> deliveredAt (holding trees found) <> ".")
      | not (null found)
      ]
    failChecks =
      [ ( check
            rules
            "MS-FILES"
            Fail
            (plural (length missing) "path" <> " missing")
            (notIn trees missing <> ".")
        )
          { checkCode = Just Absent
          }
      | not (null missing)
      ]
    builtChecks = notKnown built "; such a file may be one a build or an install writes."
    unreadChecks = notKnown notFound whyNotKnown
    notKnown paths why =
      [ check rules "MS-FILES" Unverified (plural (length paths) "path" <> " not known") (notIn trees paths <> why)
      | not (null paths)
      ]
    whyNotKnown
      | null unread = ", and no delivered repository was identified, so nothing was looked up."
      | null noCode =
          "; GitHub's lists of the files of " <> sentenceList noList <> ", at the delivered commit and at the report, could not all be read whole."
      | otherwise = "; the delivered code of " <> sentenceList noCode <> " could not be read."
    -- a repository whose archive was read lacks only GitHub's list of files
    (noList, noCode) = partition (`elem` map (targetRepo . fst) (readTrees trees)) unread

-- | The start of a sentence on paths of the report.
theReportNames :: [Text] -> Text
theReportNames = reportNames . mentioned

-- | The start of a sentence on paths of the report that none of these trees
-- holds. It names the trees that were read.
notIn :: [(Target, Maybe [FilePath])] -> [Text] -> Text
notIn trees paths =
  theReportNames paths <> case readTrees trees of
    [] -> ""
    readable -> ", which " <> isAre (length paths) <> " not in " <> deliveredAt readable

-- | The start of a sentence on names of the report that no delivered tree
-- holds.
heldNowhere :: [Text] -> Text
heldNowhere names = theReportNames names <> ", which no delivered tree holds"

-- | Whether none of the delivered trees holds a name of the report. While
-- one that may hold it could not be read, that is not known, and so not said.
heldByNone :: [Text] -> [(Target, Maybe [FilePath])] -> Text -> Bool
heldByNone unresolved trees name = allTreesRead trees unresolved && not (heldBy trees name)

-- | The files of the delivered trees that were read.
heldFiles :: [(Target, Maybe [FilePath])] -> [FilePath]
heldFiles trees = concat [files | (_, Just files) <- trees]

-- | The check of the loose names ('looseNames') that no delivered tree
-- holds.
looseChecks :: Rules -> [Text] -> [Check]
looseChecks rules unheld =
  [ check rules "MS-FILES" Unverified (plural (length unheld) "name" <> " not in the delivered code") $
      heldNowhere unheld <> "; such a name may be a branch's or a package's."
  | not (null unheld)
  ]

-- | The most addresses that are asked for the documents of one report: as
-- many answers as the comment's line has room for.
askedAtMost :: Int
askedAtMost = 3

-- | The address of each document at the root of each deployment the report
-- links, once whatever the case of the host and the scheme: the first ones,
-- up to 'askedAtMost', and how many addresses there are. A link that cannot
-- be read as an address is left out.
servedAt :: Text -> [Text] -> ([Text], Int)
servedAt report documents = (take askedAtMost addresses, length addresses)
  where
    addresses = [T.pack (show (atRoot document `relativeTo` site)) | site <- sites, document <- documents]
    atRoot document = nullURI{uriPath = "/" <> T.unpack (escapedPart document)}
    sites = nubOrdOn uriAuthority (mapMaybe (readAddress . snd) (deploymentLinks report))
    -- in lower case, since nothing after the host and its port is used
    readAddress = parseURI . escapeURIString isAllowedInURI . T.unpack . T.toLower

-- | What an address gave for a document, in one sentence that says whether
-- the commit in it is one of the delivered commits, or 'Left' that it gave
-- none. A web page is no such document: a deployment may give its own for
-- every address.
servedAnswer :: [Target] -> Text -> Either Text Response -> Either Text Text
servedAnswer targets url = \case
  Right response
    | not ("html" `T.isInfixOf` T.toLower (responseContentType response))
    , Right (_, text) <- answeredPage response ->
        Right (named <> maybe " is there, and the review found no commit in it." given (firstMatch commitPattern text))
  _ -> Left (named <> " could not be read.")
  where
    named = dropScheme url
    given commit =
      " gives commit "
        <> T.take 12 commit
        <> (if isDelivered targets commit then ", a delivered commit." else ", not a delivered commit.")

-- | A commit hash that stands alone, short or full: no number, and no part
-- of a longer identifier.
commitPattern :: Regex
commitPattern = regex "(?<![\\w-])(?=[0-9]*[a-f])(?:[0-9a-f]{40}|[0-9a-f]{7,12})(?![\\w-])"

-- | How many of the addresses were asked, where not all were, and the day,
-- since a site may have been deployed again since the report.
askedNote :: UTCTime -> [Text] -> Int -> [Text]
askedNote now asked total =
  ["Only the first " <> T.pack (show count) <> " of " <> T.pack (show total) <> " addresses were asked." | count < total]
    <> ["The answers are of " <> day now <> ", and a site may have been deployed again since the report." | count > 0]
  where
    count = length asked

-- | The check of the documents a deployment may serve, with the sentences
-- of 'askedNote' and of the answers first. Where none is 'Right', no address
-- gave a document, and the check adds that no delivered tree holds them, with
-- where such a document may be when no deployment was asked. It never passes,
-- as the grantee writes what a site gives.
servedChecks :: Rules -> [Text] -> [Either Text Text] -> [Check]
servedChecks rules served answers =
  [ check rules "MS-FILES" Unverified (plural (length served) "document" <> " a deployment may serve") $
      T.unwords (map (either id id) answers <> [heldNowhere served <> ending | all isLeft answers])
  | not (null served)
  ]
  where
    ending = if null answers then "; such a document may be one a deployment serves or a build writes." else "."

-- | The check of the paths that these trees lack and that the default
-- branch held by the time of the report.
laterChecks :: Rules -> [(Target, Maybe [FilePath])] -> [Text] -> [Check]
laterChecks rules trees added =
  [ check rules "MS-FILES" Unverified (plural (length added) "path" <> " only on the default branch") $
      notIn trees added
        <> ", but "
        <> wasWere (length added)
        <> " in a commit of the default branch dated by the time of the report."
  | not (null added)
  ]

-- | The delivered commits of these trees, each once.
deliveredAt :: [(Target, [FilePath])] -> Text
deliveredAt trees =
  sentenceList (nubOrd [targetRepo target <> " at " <> T.take 12 (targetSha target) | (target, _) <- trees])

-- | A report may write @owner\/name\/src\/A.hs@; the tree holds @src\/A.hs@.
stripRepoPrefix :: Text -> [(Target, [FilePath])] -> Text
stripRepoPrefix path trees =
  case find (\target -> prefixOf (T.toLower (targetRepo target)) (T.toLower path)) (map fst trees) of
    Just target -> T.drop (T.length (targetRepo target) + 1) path
    Nothing -> path
  where
    prefixOf prefix text = (prefix <> "/") `T.isPrefixOf` text

-- | The trees that were read, each with its files.
readTrees :: [(Target, Maybe [FilePath])] -> [(Target, [FilePath])]
readTrees trees = [(target, files) | (target, Just files) <- trees]

-- | The trees that hold one of these paths of the report.
holding :: [(Target, Maybe [FilePath])] -> [Text] -> [(Target, [FilePath])]
holding trees paths = [tree | tree@(_, files) <- readable, any (pathInFiles files) stripped]
  where
    readable = readTrees trees
    stripped = [stripRepoPrefix path readable | path <- paths]

-- | Whether one of these trees holds a path of the report.
heldBy :: [(Target, Maybe [FilePath])] -> Text -> Bool
heldBy trees path = not (null (holding trees [path]))

-- | The root license file of each delivered tree; unverified for a tree
-- that could not be read.
licenseChecks :: Rules -> [(Target, Maybe [FilePath])] -> [Check]
licenseChecks rules trees = concatMap one trees
  where
    one (target, Nothing) =
      [check rules "MS-LICENSE" Unverified (targetRepo target) ("The delivered code of " <> targetRepo target <> " at " <> T.take 12 (targetSha target) <> " could not be read.")]
    one (target, Just files) =
      let repo = targetRepo target
          short = T.take 12 (targetSha target)
       in case licenseFile files of
            Just file ->
              [ (check rules "MS-LICENSE" Pass repo (T.pack file <> " is in " <> repo <> " at " <> short <> "."))
                  { checkUrl = Just (fileUrl target file Nothing)
                  }
              ]
            Nothing ->
              [ ( check
                    rules
                    "MS-LICENSE"
                    Fail
                    repo
                    (repo <> " has no license file at the delivered commit " <> short <> ".")
                )
                  { checkSeverity = Minor
                  , checkUrl = Just (treeUrl repo (targetSha target))
                  }
              ]
