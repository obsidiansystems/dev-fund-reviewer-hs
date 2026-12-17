-- | MS-EVIDENCE: every link the delivery report cites is opened. A link
-- into the delivered code is looked up in the delivered commit rather than
-- on the branch, whatever branch or tag the link itself names. There is one
-- check per link. Links past the read limit become one check that says how
-- many were not read. Links into the Fund's own repository are not
-- checked: they point at the issue and the proposal, not at evidence.
module Dfreview.Checks.Links (linkChecks) where

import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Paths (pathInFiles)
import Dfreview.Checks.Url (LinkKind (..), classifyLink, linkRepo)
import Dfreview.Config (fundRepo)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.Config.Rules (check)
import Dfreview.GitHub (Pull (..), PullState (..), describeError, getPull, ghExists)
import Dfreview.Http (Response (..), httpGet)
import Dfreview.Markdown (Link (..), links, ownText)
import Dfreview.Registry (versionHistory)
import Dfreview.Text (plural)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))
import Dfreview.Workspace (workspaceFiles)

-- | The link checks of the delivery report: each link up to the read limit,
-- then a note for the links the limit left out.
linkChecks :: CheckInput -> IO [Check]
linkChecks input = do
  let context = inputContext input
      cited =
        [ (link, classifyLink (linkUrl link))
        | comment <- contextDelivery context
        , link <- links (ownText (reportBody comment))
        ]
      limit = readLinksPerReport (inputLimits input)
      (readNow, leftOut) = splitAt limit cited
  checks <- fmap concat (mapM (linkCheck input) readNow)
  pure (checks <> notChecked input (length leftOut))

linkCheck :: CheckInput -> (Link, LinkKind) -> IO [Check]
linkCheck input (link, kind)
  | fmap T.toLower (linkRepo kind) == Just (T.toLower fundRepo) = pure []
  | otherwise = case kind of
      LinkSkip _ -> pure []
      LinkBlob repo _ path -> deliveredOr input link repo (\target -> deliveredPath input link target path)
      LinkTree repo _ path -> deliveredOr input link repo (\target -> deliveredPath input link target path)
      LinkPull repo number -> pullCheck input link repo number
      LinkRepo repo -> existsCheck input link kind ("repos/" <> repo)
      LinkCommit repo sha -> existsCheck input link kind ("repos/" <> repo <> "/commits/" <> sha)
      LinkRelease repo tag -> existsCheck input link kind ("repos/" <> repo <> "/releases/tags/" <> tag)
      LinkIssue repo number -> existsCheck input link kind ("repos/" <> repo <> "/issues/" <> T.pack (show number))
      LinkIssueComment repo ident ->
        existsCheck input link kind ("repos/" <> repo <> "/issues/comments/" <> T.pack (show ident))
      LinkActionRun repo ident ->
        existsCheck input link kind ("repos/" <> repo <> "/actions/runs/" <> T.pack (show ident))
      LinkPage repo -> pageCheck input link repo
      LinkNpm name -> registryCheck input link "npm" Npm name
      LinkCrates name -> registryCheck input link "crates.io" Crates name
      LinkPypi name -> registryCheck input link "PyPI" Pypi name
      LinkWeb -> webCheck input link

-- | A link into a repository the review delivered is checked against the
-- files on disk; any other repository is checked through the API.
deliveredOr :: CheckInput -> Link -> Text -> (Target -> Maybe [FilePath] -> IO [Check]) -> IO [Check]
deliveredOr input link repo whenDelivered =
  case targetOf (inputContext input) repo of
    Just target -> whenDelivered target (workspaceFiles (inputWorkspace input) (targetRepo target))
    Nothing -> existsCheck input link (LinkRepo repo) ("repos/" <> repo)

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
  | pathInFiles files path = pure [finding input link Pass ("the path is in " <> commitOf target) Nothing]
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

pullCheck :: CheckInput -> Link -> Text -> Int -> IO [Check]
pullCheck input link repo number = do
  answer <- getPull (inputGitHub input) repo number
  pure $ case answer of
    Left err -> [unread input link (describeError err)]
    Right pull -> case pullState pull of
      PullMerged -> [finding input link Pass "the pull request is merged" Nothing]
      PullOpen -> [finding input link Unverified "not merged yet" Nothing]
      PullClosed ->
        [ finding
            input
            link
            Fail
            "The delivery report cites a pull request that was closed without being merged."
            Nothing
        ]

existsCheck :: CheckInput -> Link -> LinkKind -> Text -> IO [Check]
existsCheck input link kind path = do
  answer <- ghExists (inputGitHub input) path
  pure $ case answer of
    Left err -> [unread input link (describeError err)]
    Right True -> [finding input link Pass "link opens" Nothing]
    Right False -> case kind of
      LinkRepo _ -> [notShown input link]
      _ -> [finding input link Fail "The delivery report cites it, but GitHub does not have it." (Just Absent)]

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

notChecked :: CheckInput -> Int -> [Check]
notChecked _ 0 = []
notChecked input count =
  [ ( check
        (inputRules input)
        "MS-EVIDENCE"
        Unverified
        "Links not checked"
        (plural count "link" <> " of the delivery report were not checked, past the read limit.")
    )
      { checkCode = Just NotChecked
      }
  ]

targetOf :: Context -> Text -> Maybe Target
targetOf context repo =
  find (\target -> T.toLower (targetRepo target) == T.toLower repo) (contextTargets context)
