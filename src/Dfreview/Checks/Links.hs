-- | MS-EVIDENCE: every link the delivery report cites is opened. A link
-- into the delivered code is looked up in the delivered commit rather than
-- on the branch, whatever branch or tag the link itself names, and so is
-- the section of a Markdown file that a link names. Only what this
-- commit lacks is looked up on the link's branch too, as it stood when the
-- report cited it. There is one check for each address, however often the
-- report cites it. Links past the read limit, and links left when the time
-- for links has passed, become one check that says how many were not read
-- and why. Links into the Fund's own repository are not checked, except for
-- its comments and the pull request that the report calls its amendment: the
-- others point at the issue, the proposal or related work, not at evidence.
-- Files attached to the report on GitHub are not opened, and one check tells
-- their lines. A picture or a recording that the report embeds from elsewhere
-- is opened like a link, unless it is a badge. A link that names a version of
-- a package on its registry is left to the check of claimed versions. The
-- check of a deployment whose page opens says that the review did not try it
-- out, and that of a recording or a picture that it did not look at what it
-- shows.
module Dfreview.Checks.Links
  ( linkChecks
  , Cited (..)
  , reportLinks
  , amendsProposal
  , untilDeadline
  , webFindings
  , notCheckedDetail
  , Place (..)
  , placeAddress
  , wholeRepository
  , notTried
  , pullVerdict
  , pullCode
  , closedWords
  , issueState
  ) where

import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.Either (partitionEithers)
import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Checks.Delivered (branchAt, noSuchRef, pushesTo)
import Dfreview.Checks.Input (CheckInput (..), packageHistory, reportText)
import Dfreview.Checks.Paths (exactPathInFiles, isReadme)
import Dfreview.Checks.Refs (refNames)
import Dfreview.Checks.Repos (isCodeLink)
import Dfreview.Checks.Trace (ciRunPath)
import Dfreview.Checks.Url (LinkKind (..), classifyLink, isHash, linkRepo, needsRefNames, normaliseUrl, pathParts, sameRepo, sectionOf, splitRef)
import Dfreview.Checks.Usage (splitSentences)
import Dfreview.Checks.Versions (claimedPackages)
import Dfreview.Config (fundRepo)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.Config.Rules (check)
import Dfreview.Evidence.Signals.Facts (videoPattern)
import Dfreview.Evidence.Signals.Kinds (deploymentLinks)
import Dfreview.GitHub (Comment (..), GhError (..), Issue (..), Pull (..), PullState (..), describeError, getComment, getIssue, getPull, ghExists, ghRaw)
import Dfreview.Http (Response (..), escapedPart, escapedPath)
import Dfreview.Markdown (Link (..), hasSection, images, lineOfLink, links, markdownPath, ownText)
import Dfreview.Page (openPage)
import Dfreview.Regex (Regex, allMatches, matches, regexI)
import Dfreview.Spec.Notes (linesText)
import Dfreview.Text (day, linesOf, plural, wasWere)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), linkOpens, reportNames)
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Types.Milestone (Context (..), Proposal (..), ReportComment (..), Spec (..), Target (..), reportTime)
import Dfreview.Workspace (workspaceFiles, workspaceRead)
import GHC.Clock (getMonotonicTime)

-- | The longest the links of one report are opened: ten minutes, so that
-- 80 slow links, the archives and the build end within the checks job's
-- 30 minutes. The links left when it has passed are not opened.
linkSeconds :: Double
linkSeconds = 600

-- | A link of the delivery report, and where the report cites it.
data Cited = Cited
  { citedLink :: Link
  -- ^ The link where the report cites it first.
  , citedText :: Text
  -- ^ Every line of the report that cites it.
  , citedAt :: UTCTime
  -- ^ When the last comment that cites it was posted or last changed.
  }
  deriving stock (Eq, Show)

-- | The links of the delivery report, and the pictures and recordings that it
-- embeds, in the order of the lines that cite them, a line's links first, each
-- address once, with or without a slash at its end. A file attached on GitHub
-- that it embeds is left out, as 'attachedNote' counts it, and so is a badge.
reportLinks :: [ReportComment] -> [Cited]
reportLinks comments = mapMaybe (`Map.lookup` byAddress) (nubOrd (map address cited))
  where
    byAddress = Map.fromListWith (flip joined) [(address place, place) | place <- cited]
    joined first later = first{citedText = citedText first <> citedText later, citedAt = max (citedAt first) (citedAt later)}
    address = normaliseUrl . linkUrl . citedLink
    cited =
      [ Cited{citedLink = link, citedText = lineOfLink text link <> "\n", citedAt = reportTime comment}
      | comment <- comments
      , let text = ownText (reportBody comment)
      , link <- sortOn linkLine (links text <> filter (not . leftOut . linkUrl) (images text))
      ]
    leftOut url = any (`matches` url) [attachedFile, badge]

-- | The address of a badge, which shows a state, such as that of a workflow.
-- A screenshot or a recording with the word in its address is none.
badge :: Regex
badge = regexI "badge(?![^?#]*\\.(?:png|jpe?g|gif|webp|mp4|mov|webm)\\b)|shields\\.io"

-- | The link checks of the delivery report: each link up to the read limit
-- while 'linkSeconds' last, then a note for the links left out and one for
-- the attached files.
linkChecks :: CheckInput -> IO [Check]
linkChecks input = do
  let context = inputContext input
      cited = reportLinks (contextDelivery context)
      deployed = map (normaliseUrl . snd) (deploymentLinks (reportText context))
      limit = readLinksPerReport (inputLimits input)
      (readNow, leftOut) = splitAt limit cited
  started <- getMonotonicTime
  (late, checks) <- untilDeadline getMonotonicTime (started + linkSeconds) (linkCheck input) readNow
  pure (map (notTried deployed) (concat checks) <> notChecked input (length leftOut) (length late) <> attachedNote input)

-- | The check of a link, given the addresses that the report calls the
-- deployment ('deploymentLinks'), each as 'normaliseUrl' gives it. Where the
-- page of one opens, the check says that the review did not try it out. That
-- of a recording ('videoPattern') or a picture ('pictureFile') keeps its
-- words and adds that the review did not look at what it shows.
notTried :: [Text] -> Check -> Check
notTried deployed c
  | checkStatus c /= Pass = c
  | checkDetail c == linkOpens && normaliseUrl url `elem` deployed =
      c{checkDetail = "the page opens, but the review did not try out what runs there"}
  | matches videoPattern url || matches pictureFile url =
      c{checkDetail = checkDetail c <> ", but the review did not look at what it shows"}
  | otherwise = c
  where
    url = checkSubject c

-- | The address of a picture by its ending, which 'videoPattern' leaves out.
pictureFile :: Regex
pictureFile = regexI "\\.(?:png|jpe?g|svg|webp)\\b"

-- | Act on each item in turn while the clock is before the deadline: the items
-- left at the deadline, and what the action gave for the others.
untilDeadline :: IO Double -> Double -> (a -> IO b) -> [a] -> IO ([a], [b])
untilDeadline clock deadline act = fmap partitionEithers . mapM beforeDeadline
  where
    beforeDeadline item = do
      now <- clock
      if now < deadline then Right <$> act item else pure (Left item)

-- | The checks of one link of the report.
linkCheck :: CheckInput -> Cited -> IO [Check]
linkCheck input cited
  | fundPage kind && not (amendsProposal (specProposal (contextSpec (inputContext input))) cited) = pure []
  | otherwise = case kind of
      LinkSkip _ -> pure []
      LinkBlob repo ref path -> fileCheck input cited False Place{placeRepo = repo, placeRef = ref, placePath = path}
      LinkTree repo ref path -> fileCheck input cited True Place{placeRepo = repo, placeRef = ref, placePath = path}
      LinkPull repo number -> pullCheck input cited repo number
      LinkRepo repo -> repositoryCheck input cited Place{placeRepo = repo, placeRef = "HEAD", placePath = ""}
      LinkCommit repo sha -> existsCheck input link kind ("repos/" <> repo <> "/commits/" <> sha)
      LinkRelease repo tag -> existsCheck input link kind ("repos/" <> repo <> "/releases/tags/" <> tag)
      LinkIssue repo number -> issueCheck input cited repo number
      LinkIssueComment repo ident -> commentCheck input link repo ident
      LinkActionRun repo ident -> existsCheck input link kind (ciRunPath repo ident)
      LinkCompare repo _ -> pageCheck input link repo
      LinkPage repo
        | isCodeLink (linkUrl link) -> pageCheck input link repo
        | otherwise -> map (noFinding walled) <$> pageCheck input link repo
      LinkNpm name -> registryCheck input link "npm" Npm name
      LinkCrates name -> registryCheck input link "crates.io" Crates name
      LinkPypi name -> registryCheck input link "PyPI" Pypi name
      LinkWeb -> webCheck input link
  where
    link = citedLink cited
    kind = classifyLink (linkUrl link)
    walled = finding input link Unverified "the page did not open without a sign-in" (Just SignIn)

-- | Whether an address is a page of the Fund's repository that is no
-- evidence, such as the issue or the proposal. A comment there can be
-- evidence, as the word of an adopter or an evaluator.
fundPage :: LinkKind -> Bool
fundPage = \case
  LinkIssueComment _ _ -> False
  kind -> maybe False (sameRepo fundRepo) (linkRepo kind)

-- | Whether the report calls a link an amendment to this proposal: a pull
-- request of the Fund, not the proposal's own, in a sentence that speaks of
-- an amendment.
amendsProposal :: Maybe Proposal -> Cited -> Bool
amendsProposal proposal cited = case kind of
  LinkPull repo number ->
    sameRepo repo fundRepo
      && Just number /= (proposalPr <$> proposal)
      && any amending (splitSentences (citedText cited))
  _ -> False
  where
    kind = classifyLink (linkUrl (citedLink cited))
    amending sentence = matches amendmentWord sentence && kind `elem` map (classifyLink . linkUrl) (links sentence)

-- | The word for an amendment, as in "the amended scope".
amendmentWord :: Regex
amendmentWord = regexI "\\bamend\\w*"

-- | Where a file or folder is: its repository, the branch, tag or commit,
-- and its path there, which is empty for the whole repository.
data Place = Place {placeRepo :: Text, placeRef :: Text, placePath :: Text}

-- | A link to a file or folder, its place as the address alone splits it. A
-- ref may hold slashes, so the repository's branches and tags tell where it
-- ends, and until they do the link is not read.
fileCheck :: CheckInput -> Cited -> Bool -> Place -> IO [Check]
fileCheck input cited folder place = do
  names <- if needsRefNames folder parts then refNames (inputGitHub input) repo (placeRef place) else pure (Right [])
  case splitRef folder parts <$> names of
    Left GhNotFound -> pure [notShown input link]
    Left err -> pure [unread input link ("the branches and tags of " <> repo <> " could not be read: " <> describeError err)]
    Right (Left why) -> pure [unread input link why]
    Right (Right (ref, path)) -> do
      let linked = place{placeRef = ref, placePath = path}
      case targetOf (inputContext input) repo of
        Just target -> deliveredPath input cited target linked (workspaceFiles (inputWorkspace input) (targetRepo target))
        Nothing -> otherPath input link linked
  where
    link = citedLink cited
    repo = placeRepo place
    parts = placeRef place : pathParts (placePath place)

-- | A link to a file or folder of a delivered repository. A link with no
-- path is a link to the repository itself.
deliveredPath :: CheckInput -> Cited -> Target -> Place -> Maybe [FilePath] -> IO [Check]
deliveredPath input cited target place files
  | T.null (placePath place) =
      map wholeRepository <$> repositoryCheck input cited place
  | otherwise =
      maybe
        (pure [unread input link "the delivered code could not be read"])
        (pathCheck input cited target place)
        files
  where
    link = citedLink cited

-- | The check of a link to a delivered repository itself, marked as one
-- when GitHub shows the repository.
wholeRepository :: Check -> Check
wholeRepository c
  | checkStatus c == Pass = c{checkCode = Just WholeRepository}
  | otherwise = c

-- | A path of a delivered repository, looked up in the delivered commit. One
-- that is not there is a finding, unless the link's own branch had it when
-- the report cited it, as the team may have added it after the delivered
-- commit, or GitHub did not say what the branch held then.
pathCheck :: CheckInput -> Cited -> Target -> Place -> [FilePath] -> IO [Check]
pathCheck input cited target place files
  | exactPathInFiles files (placePath place) = do
      missing <- missingSection input cited target place
      pure [fromMaybe (finding input link Pass ("the path is in " <> commitOf target) Nothing) missing]
  | otherwise = do
      held <- heldAtReport input cited target place $ \sha -> ghExists (inputGitHub input) (placeAddress place{placeRef = sha})
      pure $ case held of
        Nothing ->
          [finding input link Fail (reportNames ("this path, which is not in " <> commitOf target <> ".")) (Just Absent)]
        Just onBranch ->
          [unread input link ("the path is not in " <> commitOf target <> onBranch)]
  where
    link = citedLink cited

-- | What to add to the words for a path or section that the delivered commit
-- lacks: that the link's own branch had it when the report cited it, or
-- why that is not known. The action looks for it at the commit the branch
-- held then. 'Nothing' when the branch did not have it, which is so where it
-- held the delivered commit.
heldAtReport :: CheckInput -> Cited -> Target -> Place -> (Text -> IO (Either GhError Bool)) -> IO (Maybe Text)
heldAtReport input cited target place hadIt
  -- a full commit hash is no branch
  | isHash 40 branch = pure Nothing
  | otherwise = do
      let posted = citedAt cited
      held <- branchAt posted <$> pushesTo (inputGitHub input) (placeRepo place) branch posted
      case held of
        Right (Just sha) | sha /= targetSha target -> either (notKnown . describeError) (shownAt sha) <$> hadIt sha
        Right _ -> pure Nothing
        Left why -> pure (notKnown why)
  where
    branch = placeRef place
    shownAt sha there = if there then Just (", but " <> onBranch <> ", at commit " <> T.take 12 sha) else Nothing
    notKnown why = Just ("; whether " <> onBranch <> " could not be read: " <> why)
    onBranch = (if branch == "HEAD" then "the default branch" else branch) <> " had it when the report cited it"

-- | The check of a link that names a section which a delivered Markdown file
-- does not have in the delivered commit. It is no finding, since the file
-- is there. 'Nothing' for any other link into the file, and for a file that
-- is no Markdown or could not be read.
missingSection :: CheckInput -> Cited -> Target -> Place -> IO (Maybe Check)
missingSection input cited target place = case sectionOf (linkUrl link) of
  Just section | markdownPath path -> do
    text <- workspaceRead (inputWorkspace input) (targetRepo target) file
    if maybe True (`hasSection` section) text
      then pure Nothing
      else Just . notThere <$> heldAtReport input cited target place (hadSection section)
  _ -> pure Nothing
  where
    link = citedLink cited
    path = placePath place
    file = T.unpack path
    notThere held = unread input link ("the section is not in " <> path <> " of " <> commitOf target <> fromMaybe "" held)
    hadSection section sha = do
      text <- ghRaw (inputGitHub input) (placeRepo place) sha file
      pure (if text == Left GhNotFound then Right False else (`hasSection` section) <$> text)

commitOf :: Target -> Text
commitOf target = targetRepo target <> " at " <> T.take 12 (targetSha target)

-- | A pull request the report cites, judged by the lines it stands on and
-- by whether it was closed before the last comment that cites it was posted
-- or last changed.
pullCheck :: CheckInput -> Cited -> Text -> Int -> IO [Check]
pullCheck input cited repo number = do
  answer <- getPull (inputGitHub input) repo number
  case answer of
    Left err -> map (noFinding (unread input link (describeError GhNotFound))) <$> notGiven input link repo err
    Right Pull{pullState = state, pullClosedAt = closedAt} ->
      pure [judged (if openAtCutoff input closedAt then PullOpen else state) closedAt]
  where
    link = citedLink cited
    posted = citedAt cited
    judged state closedAt =
      let (status, detail) = pullVerdict posted (citedText cited) state closedAt
       in finding input link status detail (pullCode posted state closedAt)

-- | The first check in place of one that finds a page missing, and any other
-- check as it is. GitHub answers so for an issue's number as that of a pull
-- request too, and for a page that opens only after a sign-in.
noFinding :: Check -> Check -> Check
noFinding instead c
  | checkCode c == Just Absent = instead
  | otherwise = c

-- | Whether an issue or a pull request that was closed at this time was
-- still open at the cutoff of a measurement.
openAtCutoff :: CheckInput -> Maybe UTCTime -> Bool
openAtCutoff input closedAt = or ((>) <$> closedAt <*> inputAsOf input)

-- | What a cited pull request shows, from when the last comment that cites it
-- was posted or last changed, the lines it stands on, its state and when it
-- was closed, which for a merged one is when it was merged. Merged passes,
-- and says so when the merge came after that time; open is not merged yet.
-- Closed without merging passes where a line says so, as a report may
-- cite one on purpose, and is a finding only when it was closed before
-- that time: one closed later may have been open then.
pullVerdict :: UTCTime -> Text -> PullState -> Maybe UTCTime -> (Status, Text)
pullVerdict posted said state closedAt = case state of
  PullMerged
    | Just merged <- closedAt, merged > posted -> (Pass, "the pull request is merged, on " <> day merged <> ", after the report cited it")
    | otherwise -> (Pass, "the pull request is merged")
  PullOpen -> (Unverified, "not merged yet")
  PullClosed
    | matches closedWords said -> (Pass, "closed without merging, as the delivery report says")
    | otherwise -> case closedAt of
        Nothing -> (Unverified, "closed without merging; GitHub gives no time for the close")
        Just closed
          | closed <= posted -> (Fail, "The delivery report cites a pull request that was closed without being merged on " <> day closed <> ", before the report's last change.")
          | otherwise -> (Unverified, "closed without merging on " <> day closed <> ", after the report cited it")

-- | What code reads of a cited pull request beside its status: that it was
-- closed without being merged, or merged only after the day of the report.
pullCode :: UTCTime -> PullState -> Maybe UTCTime -> Maybe CheckCode
pullCode posted state closedAt = case state of
  PullClosed -> Just ClosedUnmerged
  PullMerged | maybe False (\merged -> day merged > day posted) closedAt -> Just MergedAfterReport
  _ -> Nothing

-- | The words with which a report says that a pull request it cites was
-- not merged, as in "closed unmerged" and "superseded by". The dependencies
-- gate goes by them too ("Dfreview.Gates.Deps.Find").
closedWords :: Regex
closedWords = regexI "\\b(closed|unmerged|not merged|superseded|declined|rejected|abandoned)\\b"

-- | An issue the report cites, read as its pull request when it is one.
issueCheck :: CheckInput -> Cited -> Text -> Int -> IO [Check]
issueCheck input cited repo number = do
  answer <- getIssue (inputGitHub input) repo number
  case answer of
    Right issue@Issue{issueClosedAt = closedAt}
      | issueIsPull issue -> pullCheck input cited repo number
      | otherwise ->
          let open = issueOpen issue || openAtCutoff input closedAt
           in pure [finding input link Pass (issueState (citedAt cited) open closedAt) Nothing]
    Left err -> notGiven input link repo err
  where
    link = citedLink cited

-- | What a cited issue shows, from when the last comment that cites it was
-- posted or last changed: whether it is open, and when it was closed. An
-- open one is no finding, as a report may cite one as a known limitation.
issueState :: UTCTime -> Bool -> Maybe UTCTime -> Text
issueState posted open closedAt
  | open = "the issue is open"
  | otherwise = case closedAt of
      Nothing -> "the issue is closed; GitHub gives no time for the close"
      Just closed
        | closed > posted -> "the issue was closed on " <> day closed <> ", after the report cited it"
        | otherwise -> "the issue was closed on " <> day closed

-- | A comment the report cites, with who posted it and when.
commentCheck :: CheckInput -> Link -> Text -> Int -> IO [Check]
commentCheck input link repo ident =
  getComment (inputGitHub input) repo ident >>= either (notGiven input link repo) (pure . posted)
  where
    posted comment =
      [finding input link Pass ("the comment is by @" <> commentAuthor comment <> ", posted on " <> day (commentCreatedAt comment)) Nothing]

-- | The checks of an issue, a comment or a pull request that GitHub did not
-- give.
notGiven :: CheckInput -> Link -> Text -> GhError -> IO [Check]
notGiven input link repo = \case
  GhNotFound -> gone input link repo
  err -> pure [unread input link (describeError err)]

-- | A link to a repository's own page. That of a delivered one shows its
-- README, in which a section the link names is looked up first.
repositoryCheck :: CheckInput -> Cited -> Place -> IO [Check]
repositoryCheck input cited place = do
  missing <- maybe (pure Nothing) (uncurry (missingSection input cited)) readme
  case missing of
    Just lacking -> pure [lacking]
    Nothing -> existsCheck input (citedLink cited) (LinkRepo repo) ("repos/" <> repo)
  where
    repo = placeRepo place
    readme = do
      target <- targetOf (inputContext input) repo
      files <- workspaceFiles (inputWorkspace input) (targetRepo target)
      path <- find isReadme files
      pure (target, place{placePath = T.pack path})

existsCheck :: CheckInput -> Link -> LinkKind -> Text -> IO [Check]
existsCheck input link kind path = do
  found <- ghExists (inputGitHub input) path
  answer <- case (kind, found) of
    (LinkRelease repo tag, Right False) -> ghExists (inputGitHub input) ("repos/" <> repo <> "/git/ref/tags/" <> tag)
    _ -> pure found
  opened input link missing answer
  where
    missing = case kind of
      LinkRepo _ -> pure [notShown input link]
      _ -> maybe (pure [absent input link]) (gone input link) (linkRepo kind)

-- | The checks of a link from GitHub's answer whether it has the page: the
-- ones given when it does not, or when the link's ref is no commit there.
opened :: CheckInput -> Link -> IO [Check] -> Either GhError Bool -> IO [Check]
opened input link missing = \case
  Right True -> pure [finding input link Pass linkOpens Nothing]
  Right False -> missing
  Left err
    | noSuchRef err -> missing
    | otherwise -> pure [unread input link (describeError err)]

-- | A file or folder of a repository the review does not deliver.
otherPath :: CheckInput -> Link -> Place -> IO [Check]
otherPath input link place = do
  answer <- ghExists (inputGitHub input) (placeAddress place)
  opened input link (gone input link (placeRepo place)) answer

-- | The path of GitHub's API that answers whether a place exists.
placeAddress :: Place -> Text
placeAddress place
  | T.null (placePath place) = "repos/" <> placeRepo place <> "/commits/" <> ref
  | otherwise = "repos/" <> placeRepo place <> "/contents/" <> escapedPath (placePath place) <> "?ref=" <> ref
  where
    ref = escapedPart (placeRef place)

pageCheck :: CheckInput -> Link -> Text -> IO [Check]
pageCheck input link repo = do
  checks <- webCheck input link
  if map checkCode checks == [Just Absent] then gone input link repo else pure checks

-- | A page GitHub answers as missing, as it answers every page of a
-- repository it does not show: gone only when the repository shows.
gone :: CheckInput -> Link -> Text -> IO [Check]
gone input link repo = do
  shown <- ghExists (inputGitHub input) ("repos/" <> repo)
  pure $ case shown of
    Right True -> [absent input link]
    Right False -> [notShown input link]
    Left err -> [unread input link (describeError err)]

-- | A page GitHub does not have, of a repository it shows.
absent :: CheckInput -> Link -> Check
absent input link = finding input link Fail "The delivery report cites it, but GitHub does not have it." (Just Absent)

-- | A repository GitHub answers as one it does not have, as it answers a
-- private one.
notShown :: CheckInput -> Link -> Check
notShown input link = finding input link Unverified "GitHub does not show this repository; it may be private." (Just MaybePrivate)

-- | The check of a link to a package's page on its registry. A link that
-- names a version of a package that is there is left to the check of
-- claimed versions, which says whether that version was published.
registryCheck :: CheckInput -> Link -> Text -> Ecosystem -> Text -> IO [Check]
registryCheck input link registry ecosystem name = do
  answer <- packageHistory input ecosystem name
  pure $ case answer of
    Left why -> [unread input link ("the " <> registry <> " could not be read: " <> why)]
    Right [] ->
      [ finding
          input
          link
          Fail
          ("The delivery report cites a package page on " <> registry <> ", which has no such package.")
          (Just Absent)
      ]
    Right _ -> [finding input link Pass ("the package is on " <> registry) Nothing | null (claimedPackages (linkUrl link))]

webCheck :: CheckInput -> Link -> IO [Check]
webCheck input link = webFindings input link <$> openPage (inputHttp input) (linkUrl link)

-- | The check of a link to a page on the web, from what reading the page
-- gave: why it could not be read, or its answer.
webFindings :: CheckInput -> Link -> Either Text Response -> [Check]
webFindings input link answer =
  case answer of
    Left why -> [unread input link why]
    Right response -> map (answeredAt (responseUrl response)) $ case responseStatus response of
      status
        | status >= 200 && status < 300 -> [finding input link Pass linkOpens Nothing]
        | status == 401 ->
            [finding input link Unverified "the page asks for a sign-in" (Just SignIn)]
        | status == 403 ->
            [unread input link "the page refused the read (403); a browser may still open it"]
        | status == 404 -> [missing "was not found (404); it may be deleted or need a sign-in"]
        | status == 405 ->
            [finding input link Pass "the address answers, and takes another kind of request (405)" Nothing]
        | status == 410 -> [missing "is gone"]
        | otherwise ->
            [finding input link Unverified ("the page answered " <> T.pack (show status)) Nothing]
  where
    missing why = finding input link Fail ("The delivery report cites it, but the page " <> why <> ".") (Just Absent)
    -- a reader sees the page at the address that answered, after redirects
    answeredAt answered c = c{checkUrl = Just answered}

-- | A check about one link, at the link's line and address.
finding :: CheckInput -> Link -> Status -> Text -> Maybe CheckCode -> Check
finding input link status detail code =
  (check (inputRules input) "MS-EVIDENCE" status (linkUrl link) detail)
    { checkUrl = Just (linkUrl link)
    , checkLine = Just (linkLine link)
    , checkCode = code
    }

unread :: CheckInput -> Link -> Text -> Check
unread input link detail = finding input link Unverified detail Nothing

-- | The note for the links that were not opened: those past the read
-- limit, and those left when the time for links had passed.
notChecked :: CheckInput -> Int -> Int -> [Check]
notChecked _ 0 0 = []
notChecked input overLimit late =
  [ (check (inputRules input) "MS-EVIDENCE" Unverified "Links not checked" (notCheckedDetail overLimit late))
      { checkCode = Just NotChecked
      }
  ]

-- | What that note says: how many links were not checked, and whether the
-- read limit, the time for links or both left them out.
notCheckedDetail :: Int -> Int -> Text
notCheckedDetail overLimit late =
  plural leftOut "link" <> " of the delivery report " <> wasWere leftOut <> " not checked, past " <> why <> "."
  where
    leftOut = overLimit + late
    why
      | late == 0 = "the read limit"
      | overLimit == 0 = "the ten minutes the links are given"
      | otherwise = "the read limit or the ten minutes the links are given"

-- | The note for the files attached to the report on GitHub, such as a
-- picture or a video: how many there are, and their lines.
attachedNote :: CheckInput -> [Check]
attachedNote input =
  [ check (inputRules input) "MS-EVIDENCE" Unverified (plural (length files) "attached file" <> " not opened") $
      "See " <> linesText [(n, n) | n <- nubOrd (map fst files)] <> " of the delivery report."
  | not (null files)
  ]
  where
    files =
      nubOrdOn
        snd
        [ (n, url)
        | comment <- contextDelivery (inputContext input)
        , (n, line) <- zip [1 ..] (linesOf (ownText (reportBody comment)))
        , url <- allMatches attachedFile line
        ]

-- | The address of a file attached to an issue or a comment on GitHub. It
-- is looked for in the lines, which also hold one that neither 'links' nor
-- 'images' gives, such as that of a video in HTML.
attachedFile :: Regex
attachedFile = regexI "https://github\\.com/user-attachments/[\\w/.-]+"

targetOf :: Context -> Text -> Maybe Target
targetOf context repo = find (sameRepo repo . targetRepo) (contextTargets context)
