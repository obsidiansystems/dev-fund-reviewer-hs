-- | MS-EVIDENCE: every link the delivery report cites is opened. A link
-- into the delivered code is looked up in the delivered commit rather than
-- on the branch, whatever branch or tag the link itself names. There is one
-- check per link. Links past the read limit, and links left when the time
-- for links has passed, become one check that says how many were not read
-- and why. Links into the Fund's own repository are not checked: they
-- point at the issue and the proposal, not at evidence.
module Dfreview.Checks.Links (linkChecks, notCheckedDetail, pullVerdict, issueState) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.List (find)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime)
import Dfreview.Checks.Delivered (noSuchRef)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Paths (exactPathInFiles)
import Dfreview.Checks.Url (LinkKind (..), classifyLink, linkRepo, needsRefNames, splitRef)
import Dfreview.Config (fundRepo)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.Config.Rules (check)
import Dfreview.GitHub (GhError (..), GitHub, Issue (..), Pull (..), PullState (..), describeError, getIssue, getPull, ghExists, ghGet)
import Dfreview.Http (Response (..), httpGet)
import Dfreview.Markdown (Link (..), links, ownText)
import Dfreview.Regex (Regex, matches, regexI)
import Dfreview.Registry (versionHistory)
import Dfreview.Text (day, lineRange, plural)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..), reportTime)
import Dfreview.Workspace (workspaceFiles)
import GHC.Clock (getMonotonicTime)
import Network.HTTP.Types.URI (urlEncode)

-- | The longest the links of one report are opened: ten minutes, so that
-- 80 slow links, the archives and the build end within the checks job's
-- 30 minutes. The links left when it has passed are not opened.
linkSeconds :: Double
linkSeconds = 600

-- | The link checks of the delivery report: each link up to the read limit
-- while 'linkSeconds' last, then a note for the links left out.
linkChecks :: CheckInput -> IO [Check]
linkChecks input = do
  let context = inputContext input
      cited =
        [ (comment, link)
        | comment <- contextDelivery context
        , link <- links (ownText (reportBody comment))
        ]
      limit = readLinksPerReport (inputLimits input)
      (readNow, leftOut) = splitAt limit cited
  started <- getMonotonicTime
  (checks, late) <- openUntil (started + linkSeconds) readNow
  pure (checks <> notChecked input (length leftOut) late)
  where
    openUntil _ [] = pure ([], 0)
    openUntil deadline (next@(comment, link) : rest) = do
      now <- getMonotonicTime
      if now >= deadline
        then pure ([], length (next : rest))
        else do
          found <- linkCheck input comment (link, classifyLink (linkUrl link))
          (more, late) <- openUntil deadline rest
          pure (found <> more, late)

-- | The checks of one link, which the comment cites.
linkCheck :: CheckInput -> ReportComment -> (Link, LinkKind) -> IO [Check]
linkCheck input comment (link, kind)
  | fmap T.toLower (linkRepo kind) == Just (T.toLower fundRepo) = pure []
  | otherwise = case kind of
      LinkSkip _ -> pure []
      LinkBlob repo ref path -> fileCheck input link repo False ref path
      LinkTree repo ref path -> fileCheck input link repo True ref path
      LinkPull repo number -> pullCheck input comment link repo number
      LinkRepo repo -> existsCheck input link kind ("repos/" <> repo)
      LinkCommit repo sha -> existsCheck input link kind ("repos/" <> repo <> "/commits/" <> sha)
      LinkRelease repo tag -> existsCheck input link kind ("repos/" <> repo <> "/releases/tags/" <> tag)
      LinkIssue repo number -> issueCheck input comment link repo number
      LinkIssueComment repo ident ->
        existsCheck input link kind ("repos/" <> repo <> "/issues/comments/" <> T.pack (show ident))
      LinkActionRun repo ident ->
        existsCheck input link kind ("repos/" <> repo <> "/actions/runs/" <> T.pack (show ident))
      LinkPage repo -> pageCheck input link repo
      LinkNpm name -> registryCheck input link "npm" Npm name
      LinkCrates name -> registryCheck input link "crates.io" Crates name
      LinkPypi name -> registryCheck input link "PyPI" Pypi name
      LinkWeb -> webCheck input link

-- | A link to a file or folder. A ref may hold slashes, so the repository's
-- branches and tags tell where it ends, and until they do the link is not read.
fileCheck :: CheckInput -> Link -> Text -> Bool -> Text -> Text -> IO [Check]
fileCheck input link repo folder first rest = do
  let parts = first : filter (not . T.null) (T.splitOn "/" rest)
  names <- if needsRefNames folder parts then refNames (inputGitHub input) repo first else pure (Right [])
  case splitRef folder parts <$> names of
    Left GhNotFound -> pure [notShown input link]
    Left err -> pure [unread input link ("the branches and tags of " <> repo <> " could not be read: " <> describeError err)]
    Right (Left why) -> pure [unread input link why]
    Right (Right (ref, path)) -> case targetOf (inputContext input) repo of
      Just target -> deliveredPath input link target path (workspaceFiles (inputWorkspace input) (targetRepo target))
      Nothing -> otherPath input link repo ref path

-- | The names of a repository's branches and tags that start with a text.
refNames :: GitHub -> Text -> Text -> IO (Either GhError [Text])
refNames gh repo start = fmap concat . sequence <$> mapM named ["heads", "tags"]
  where
    named space =
      fmap (mapMaybe (T.stripPrefix ("refs/" <> space <> "/") . refAnswerName)) <$> ghGet gh ("repos/" <> repo <> "/git/matching-refs/" <> space <> "/" <> escaped start)

-- | A ref as GitHub lists it, by its whole name, such as @refs/heads/main@.
newtype RefAnswer = RefAnswer {refAnswerName :: Text}

instance FromJSON RefAnswer where
  parseJSON = withObject "ref" $ \o -> RefAnswer <$> o .: "ref"

-- | A link to a file or folder of a delivered repository. A link with no
-- path is a link to the repository itself.
deliveredPath :: CheckInput -> Link -> Target -> Text -> Maybe [FilePath] -> IO [Check]
deliveredPath input link target path files
  | T.null path =
      existsCheck input link (LinkRepo (targetRepo target)) ("repos/" <> targetRepo target)
  | otherwise =
      maybe
        (pure [unread input link "the delivered code could not be read"])
        (pathCheck input link target path)
        files

pathCheck :: CheckInput -> Link -> Target -> Text -> [FilePath] -> IO [Check]
pathCheck input link target path files
  | exactPathInFiles files path = pure [finding input link Pass ("the path is in " <> commitOf target) Nothing]
  | otherwise =
      pure
        [ finding
            input
            link
            Fail
            ("The delivery report names this path, which is not in " <> commitOf target <> ".")
            (Just Absent)
        ]

commitOf :: Target -> Text
commitOf target = targetRepo target <> " at " <> T.take 12 (targetSha target)

-- | A pull request a comment of the report cites, judged by the line it
-- stands on and by whether it was closed before the comment was posted or
-- last changed.
pullCheck :: CheckInput -> ReportComment -> Link -> Text -> Int -> IO [Check]
pullCheck input comment link repo number = do
  answer <- getPull (inputGitHub input) repo number
  pure $ case answer of
    Left err -> [unread input link (describeError err)]
    Right pull ->
      let (status, detail) = pullVerdict (reportTime comment) said (pullState pull) (pullClosedAt pull)
       in [finding input link status detail Nothing]
  where
    said = fromMaybe "" (lineRange (linkLine link) (linkLine link) (ownText (reportBody comment)))

-- | What a cited pull request shows, from when the comment that cites it
-- was posted or last changed, the line it stands on, its state and when it
-- was closed, which for a merged one is when it was merged. Merged passes,
-- and says so when the merge came after that time; open is not merged yet.
-- Closed without merging passes where the line says so, as a report may
-- cite one on purpose, and is a finding only when it was closed before
-- that time: one closed later may have been open then.
pullVerdict :: UTCTime -> Text -> PullState -> Maybe UTCTime -> (Status, Text)
pullVerdict posted said state closedAt = case state of
  PullMerged
    | Just merged <- closedAt, merged > posted -> (Pass, "the pull request is merged, on " <> day merged <> ", after the report was posted")
    | otherwise -> (Pass, "the pull request is merged")
  PullOpen -> (Unverified, "not merged yet")
  PullClosed
    | matches closedWords said -> (Pass, "closed without merging, as the delivery report says")
    | Just closed <- closedAt, closed <= posted -> (Fail, "The delivery report cites a pull request that was closed without being merged on " <> day closed <> ", before the report was posted.")
    | Just closed <- closedAt -> (Unverified, "closed without merging on " <> day closed <> ", after the report was posted")
    | otherwise -> (Unverified, "closed without merging; GitHub gives no time for the close")

-- | The words with which a report says that a pull request it cites was
-- not merged, as in "closed unmerged" and "superseded by".
closedWords :: Regex
closedWords = regexI "\\b(closed|unmerged|not merged|superseded|declined|rejected|abandoned)\\b"

-- | An issue a comment of the report cites, read as its pull request when
-- it is one.
issueCheck :: CheckInput -> ReportComment -> Link -> Text -> Int -> IO [Check]
issueCheck input comment link repo number = do
  answer <- getIssue (inputGitHub input) repo number
  case answer of
    Right issue
      | issueIsPull issue -> pullCheck input comment link repo number
      | otherwise -> pure [finding input link Pass (issueState (reportTime comment) (issueOpen issue) (issueClosedAt issue)) Nothing]
    Left GhNotFound -> gone input link repo
    Left err -> pure [unread input link (describeError err)]

-- | What a cited issue shows, from when the comment that cites it was
-- posted or last changed: whether it is open, and when it was closed. An
-- open one is no finding, as a report may cite one as a known limitation.
issueState :: UTCTime -> Bool -> Maybe UTCTime -> Text
issueState posted open closedAt
  | open = "the issue is open"
  | Just closed <- closedAt, closed > posted = "the issue was closed on " <> day closed <> ", after the report was posted"
  | Just closed <- closedAt = "the issue was closed on " <> day closed
  | otherwise = "the issue is closed; GitHub gives no time for the close"

existsCheck :: CheckInput -> Link -> LinkKind -> Text -> IO [Check]
existsCheck input link kind path = do
  found <- ghExists (inputGitHub input) path
  answer <- case (kind, found) of
    (LinkRelease repo tag, Right False) -> ghExists (inputGitHub input) ("repos/" <> repo <> "/git/ref/tags/" <> tag)
    _ -> pure found
  case answer of
    Left err | not (noSuchRef err) -> pure [unread input link (describeError err)]
    Right True -> pure [finding input link Pass "link opens" Nothing]
    _ -> case kind of
      LinkRepo _ -> pure [notShown input link]
      _ -> maybe (pure [finding input link Fail "The delivery report cites it, but GitHub does not have it." (Just Absent)]) (gone input link) (linkRepo kind)

-- | A file or folder of a repository the review does not deliver.
otherPath :: CheckInput -> Link -> Text -> Text -> Text -> IO [Check]
otherPath input link repo ref path = do
  answer <- ghExists (inputGitHub input) address
  case answer of
    Right True -> pure [finding input link Pass "link opens" Nothing]
    Left err | not (noSuchRef err) -> pure [unread input link (describeError err)]
    _ -> gone input link repo
  where
    address
      | T.null path = "repos/" <> repo <> "/commits/" <> escaped ref
      | otherwise = "repos/" <> repo <> "/contents/" <> T.intercalate "/" (map escaped (T.splitOn "/" path)) <> "?ref=" <> escaped ref

-- | One part of an address, with every character but @A-Za-z0-9-_.~@ escaped.
escaped :: Text -> Text
escaped = TE.decodeLatin1 . urlEncode True . TE.encodeUtf8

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
    Left err -> [unread input link (describeError err)]
    Right True -> [finding input link Fail "The delivery report cites it, but GitHub does not have it." (Just Absent)]
    Right False -> [notShown input link]

-- | A repository GitHub answers as one it does not have, as it answers a
-- private one.
notShown :: CheckInput -> Link -> Check
notShown input link = finding input link Unverified "GitHub does not show this repository; it may be private." (Just MaybePrivate)

registryCheck :: CheckInput -> Link -> Text -> Ecosystem -> Text -> IO [Check]
registryCheck input link registry ecosystem name = do
  answer <- versionHistory (inputHttp input) ecosystem name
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
    Right _ -> [finding input link Pass ("the package is on " <> registry) Nothing]

webCheck :: CheckInput -> Link -> IO [Check]
webCheck input link = do
  answer <- httpGet (inputHttp input) (linkUrl link)
  pure $ case answer of
    Left why -> [unread input link why]
    Right response -> case responseStatus response of
      status
        | status >= 200 && status < 300 -> [finding input link Pass "link opens" Nothing]
        | status == 401 || status == 403 ->
            [finding input link Unverified "the page asks for a sign-in" (Just SignIn)]
        | status == 404 || status == 410 ->
            [finding input link Fail "The delivery report cites it, but the page is gone." (Just Absent)]
        | otherwise ->
            [finding input link Unverified ("the page answered " <> T.pack (show status)) Nothing]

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
  plural (overLimit + late) "link" <> " of the delivery report were not checked, past " <> why <> "."
  where
    why
      | late == 0 = "the read limit"
      | overLimit == 0 = "the ten minutes the links are given"
      | otherwise = "the read limit or the ten minutes the links are given"

targetOf :: Context -> Text -> Maybe Target
targetOf context repo =
  find (\target -> T.toLower (targetRepo target) == T.toLower repo) (contextTargets context)
