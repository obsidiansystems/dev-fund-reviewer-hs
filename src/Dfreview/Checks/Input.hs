-- | What every code check is given, and what several of them share.
module Dfreview.Checks.Input
  ( CheckInput (..)
  , reportText
  , packageHistory
  , deliveredTrees
  , unreadRepos
  , allTreesRead
  , lineFinding
  , atLine
  , markGuess
  , failedDetail
  , fileUrl
  , targetUrl
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.AsOf (itemsAt)
import Dfreview.Checks.Report (ownWords)
import Dfreview.Config.Limits (ReadLimits)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.GitHub (GitHub)
import Dfreview.Http (Http)
import Dfreview.Registry (Published (..), versionHistory)
import Dfreview.Types.Check (Check (..), RuleId, Status (..), findingDetail, foldedDetail)
import Dfreview.Types.Claim (Ecosystem)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))
import Dfreview.Verify.Claims.Common (blobUrl, treeUrl)
import Dfreview.Workspace (Workspace, workspaceFiles)

data CheckInput = CheckInput
  { inputRules :: Rules
  , inputLimits :: ReadLimits
  , inputGitHub :: GitHub
  , inputHttp :: Http
  , inputContext :: Context
  -- ^ The issue, the criteria, the delivery report and the delivered commits.
  , inputWorkspace :: Workspace
  -- ^ The delivered code on disk.
  , inputGrantees :: [Text]
  , inputUnresolved :: [Text]
  -- ^ The delivered repositories whose delivered commit is not known: the
  -- repository is past the limit of a review and was not looked at, a cited
  -- tag or commit could not be looked up, or no branch head of it before
  -- the report could be read. None of their code was read.
  , inputAsOf :: Maybe UTCTime
  -- ^ For a measurement of a past milestone: no package version published
  -- after this time is read, and what was closed after it counts as open.
  }

-- | The delivery report as the checks read it: the comments' own text.
reportText :: Context -> Text
reportText = ownWords . contextDelivery

-- | The versions of a package on its registry, as 'versionHistory' gives
-- them, up to the review's cutoff if it has one.
packageHistory :: CheckInput -> Ecosystem -> Text -> IO (Either Text [Published])
packageHistory input ecosystem name =
  fmap (itemsAt (inputAsOf input) (Just . publishedAt)) <$> versionHistory (inputHttp input) ecosystem name

-- | The delivered repositories, each with its files, or 'Nothing' when
-- its code could not be read.
deliveredTrees :: CheckInput -> [(Target, Maybe [FilePath])]
deliveredTrees input =
  [ (target, workspaceFiles (inputWorkspace input) (targetRepo target))
  | target <- contextTargets (inputContext input)
  ]

-- | The delivered repositories whose code was not read: those whose tree
-- could not be read, then the unresolved ones.
unreadRepos :: [(Target, Maybe [FilePath])] -> [Text] -> [Text]
unreadRepos trees unresolved = [targetRepo target | (target, Nothing) <- trees] <> unresolved

-- | Whether a repository was delivered and the code of every one was read,
-- so that a file no tree holds is in none of them.
allTreesRead :: [(Target, Maybe [FilePath])] -> [Text] -> Bool
allTreesRead trees unresolved = not (null trees) && null (unreadRepos trees unresolved)

-- | A failed check of a line of a delivery comment. Its detail is a sentence
-- that starts with the line, given the words after that.
lineFinding :: Rules -> RuleId -> ReportComment -> Int -> Text -> Check
lineFinding rules rule comment number rest = atLine comment number (check rules rule Fail line (line <> rest))
  where
    line = "Line " <> T.pack (show number) <> " of the delivery report"

-- | A check with the line of the delivery comment that it is about, and with
-- that comment's address.
atLine :: ReportComment -> Int -> Check -> Check
atLine comment number found = found{checkLine = Just number, checkUrl = Just (reportUrl comment)}

-- | A check that read all these trees, marked when the commit of one is a
-- guess.
markGuess :: [(Target, Maybe [FilePath])] -> Check -> Check
markGuess trees c = c{checkAtGuess = any (targetGuessed . fst) trees}

-- | The most characters of a failed check's detail that the posted comment
-- shows. A check at a guessed commit stands in a fold, any other is a finding.
failedDetail :: Target -> Int
failedDetail target = if targetGuessed target then foldedDetail else findingDetail

-- | GitHub's page of a file at the delivered commit, or of a line of it in
-- the plain view, the only one that shows a Markdown file's lines.
fileUrl :: Target -> FilePath -> Maybe Int -> Text
fileUrl target path line = blobUrl (targetRepo target) (targetSha target) (T.pack path) Nothing <> maybe "" (("?plain=1#L" <>) . T.pack . show) line

-- | GitHub's page of the delivered code, or of the repository when no commit
-- of it was taken as delivered.
targetUrl :: Target -> Text
targetUrl Target{targetRepo = repo, targetSha = sha}
  | T.null sha = "https://github.com/" <> repo
  | otherwise = treeUrl repo sha
