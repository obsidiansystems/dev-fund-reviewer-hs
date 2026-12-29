-- | MS-FILES: the repository paths the delivery report names, at each
-- delivered commit. MS-LICENSE and MS-CI are reported together with it. A
-- named document that no tree holds is asked for at the deployments the
-- report links, and a name that may be no path is never missing. A path that
-- labels a link to it is left to the check of that link. So is one that the
-- report links and also names outside the link, unless it is missing.
module Dfreview.Checks.Files (fileChecks, pathChecks, looseChecks, heldByNone, servedAt, servedAnswer, askedNote, servedChecks) where

import Control.Monad (forM)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (isLeft)
import Data.List (find, partition)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime)
import Dfreview.Checks.Attestations (isDelivered)
import Dfreview.Checks.Ci (ciChecks)
import Dfreview.Checks.Delivered (BranchHead (..), headAtReport)
import Dfreview.Checks.Input (CheckInput (..), allTreesRead, deliveredTrees, markGuess, reportText, targetUrl, unreadRepos)
import Dfreview.Checks.License (licenseChecks)
import Dfreview.Checks.Paths (candidatePaths, libraryName, linkedPlace, looseNames, mayBeBuilt, mayBeServed, pathInFiles, pathLabels)
import Dfreview.Checks.Url (dropScheme, linksInto)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Evidence.Signals.Kinds (deploymentLinks)
import Dfreview.GitHub (GitHub, TreeAnswer (..), getTree, logUnread)
import Dfreview.Http (Response (..), escapedPart, httpGet, readAddress)
import Dfreview.Markdown (codeSpans, linkUrl, links, ownText)
import Dfreview.Page (Page (..), answeredPage)
import Dfreview.Regex (Regex, firstMatch, matches, regex)
import Dfreview.Text (day, isAre, mentioned, plural, sentenceList, wasWere)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), reportNames)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..), contextReportTime, contextRepos)
import Network.URI (URI (..), nullURI, relativeTo)

-- | The file, license and CI checks of the delivery. While a named path is
-- in none of the archives, GitHub's own lists of files are read too: at the
-- delivered commits, also for a folder or a pattern, then at the default
-- branches' heads at the report.
fileChecks :: CheckInput -> IO [Check]
fileChecks input = do
  listed <- whileMissing archives (named <> looseIn archives) (\target -> filesAt gh (targetRepo target) (targetSha target))
  let trees = archives <> listed
  later <- whileMissing trees named (laterFiles gh (contextReportTime context))
  let unread = unreadRepos later unresolved
      unheld = heldByNone unread trees
      -- a linked path has its line in the check of the link, which may not have
      -- got to look, so one that is missing has a line here all the same
      hasLine path = not (isLinked path) || (unheld path && not (heldBy later path))
      (added, others) = partition (\path -> heldBy later path && not (heldBy trees path)) (filter hasLine named)
      (served, paths) = partition (\path -> mayBeServed path && unheld path) others
      (nowhere, loose) = partition unheld (looseIn trees)
      (asked, total) = servedAt (reportText context) served
  now <- getCurrentTime
  answers <- mapM (\url -> servedAnswer (map fst trees) url <$> httpGet (inputHttp input) url) asked
  license <- licenseChecks input
  ci <- ciChecks input
  pure $
    -- the folders and patterns first, as the check names eight paths at most
    pathChecks rules (loose <> paths) unread trees
      -- at a guessed commit they are marked, as another commit may hold the names
      <> map (markGuess trees) (looseChecks rules nowhere <> servedChecks rules served (map Left (askedNote now asked total) <> answers))
      <> laterChecks rules trees added
      <> license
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
    looseIn trees = filter (not . isLinked) (looseNames (heldFiles trees) spans)
    -- whether a link of the report leads to this path in a delivered repository
    isLinked path = any (\place -> ("/" <> path) `T.isSuffixOf` ("/" <> place)) linked
    linked = concatMap (mapMaybe linkedPlace . (`linksInto` reportLinks)) (contextRepos context)
    reportLinks = map linkUrl (links (reportText context))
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
  answer <- getTree gh repo sha
  case answer of
    Right (TreeAnswer files) -> pure (Just files)
    Left err ->
      Nothing <$ logUnread ("the list of all files of " <> repo <> " at " <> T.take 12 sha) "no path is reported missing" err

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

-- | The code spans of the report, where it names paths, but not those that
-- label a link to the path they name.
reportSpans :: CheckInput -> [Text]
reportSpans input = concatMap (spansIn . ownText . reportBody) (contextDelivery (inputContext input))
  where
    spansIn text = map snd (filter (`notElem` pathLabels text) (codeSpans text))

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
      [ (check rules "MS-FILES" Pass (plural (length found) "path") (mentioned found <> " found in " <> deliveredAt holders <> "."))
          { checkUrl = firstUrl holders
          }
      | not (null found)
      , let holders = holding trees found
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
          , checkUrl = firstUrl readable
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
      | otherwise = "; the review did not read the delivered code of " <> sentenceList noCode <> "."
    -- a repository whose archive was read lacks only GitHub's list of files
    (noList, noCode) = partition (`elem` map (targetRepo . fst) readable) unread
    readable = readTrees trees

-- | GitHub's page of the first of these delivered trees.
firstUrl :: [(Target, [FilePath])] -> Maybe Text
firstUrl = fmap (targetUrl . fst) . listToMaybe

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
    -- in lower case, since nothing after the host and its port is used
    sites = nubOrdOn uriAuthority (mapMaybe (readAddress . T.toLower . snd) (deploymentLinks report))

-- | What an address gave for a document, in one sentence that says whether
-- the commit in it is one of the delivered commits, or 'Left' that it gave
-- none. A web page is no such document: a deployment may give its own for
-- every address.
servedAnswer :: [Target] -> Text -> Either Text Response -> Either Text Text
servedAnswer targets url = \case
  Right response
    | not ("html" `T.isInfixOf` T.toLower (responseContentType response))
    , Right page <- answeredPage response ->
        Right (named <> maybe " is there, and the review found no commit in it." given (firstMatch commitPattern (pageText page)))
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
