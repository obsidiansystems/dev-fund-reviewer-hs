-- | What the code checks read of a review, and what they say of it, for the
-- specs. A review is a delivery report and the delivered commits, and a
-- GitHub in memory answers the reads of GitHub and of the web.
module Dfreview.Checks.TestInput (checking, checkingCode, inputOnDisk, sdk, outcome) where

import Control.Monad (forM_)
import Data.Aeson (Value (..))
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.GitHub (GitHub)
import Dfreview.StandIn (Answers, answering, asking, commentAddress, issueAddress, webReader)
import Dfreview.Types.Check (Check (..), Status)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), IssueState (..), ReportComment (..), Spec (..), SpecSource (..), Target (..))
import Dfreview.Workspace (localWorkspace)
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)

-- | What these checks give for a review whose delivery report is these
-- comments and which delivers these commits, when GitHub and the web answer
-- so, and the paths they asked for.
checking :: (CheckInput -> IO a) -> [Text] -> [Target] -> Answers -> IO (a, [Text])
checking checks report targets answer = asking answer $ \gh -> checks =<< testInput gh report targets

-- | The same for a review whose delivered code is on disk: each delivered
-- commit comes with its files, each a path and its text.
checkingCode :: (CheckInput -> IO a) -> [Text] -> [(Target, [(FilePath, Text)])] -> Answers -> IO (a, [Text])
checkingCode checks report delivered answer = withSystemTempDirectory "dfreview-checks" $ \dir -> do
  let folderOf target = dir </> T.unpack (targetRepo target)
  forM_ [(folderOf target </> path, text) | (target, files) <- delivered, (path, text) <- files] $ \(file, text) -> do
    createDirectoryIfMissing True (takeDirectory file)
    TIO.writeFile file text
  checking (\input -> checks =<< onDisk input [(target, folderOf target) | (target, _) <- delivered]) report (map fst delivered) answer

-- | The input of the checks of a review whose delivery report is these
-- comments, which grantee-one posted on 5 January 2026, and which delivers
-- these commits, with no delivered code on disk.
testInput :: GitHub -> [Text] -> [Target] -> IO CheckInput
testInput gh report targets = do
  workspace <- localWorkspace "" []
  pure
    CheckInput
      { inputRules = Map.empty
      , inputLimits = ReadLimits{readLinksPerReport = 80, readReposPerReport = 6, readBodyBytes = 100_000}
      , inputGitHub = gh
      , inputHttp = webReader gh
      , inputContext =
          Context
            { contextIssue = IssueRef{issueRefNumber = issue, issueRefTitle = "Milestone 1", issueRefUrl = issueAddress issue, issueRefState = Open, issueRefBody = ""}
            , contextSpec = Spec{specSource = FromProposal, specMilestone = Just "1", specCriteria = [], specNotJudged = [], specProposal = Nothing, specChampionLines = [], specOrganization = Nothing, specNotes = []}
            , contextDelivery = zipWith comment [1 ..] report
            , contextLater = []
            , contextEarlier = []
            , contextOthers = []
            , contextTargets = targets
            }
      , inputWorkspace = workspace
      , inputGrantees = ["grantee-one"]
      , inputUnresolved = []
      , inputAsOf = Nothing
      }
  where
    issue = 7
    comment ident body =
      ReportComment
        { reportId = ident
        , reportAuthor = "grantee-one"
        , reportCreatedAt = UTCTime (fromGregorian 2026 1 5) 0
        , reportEditedAt = Nothing
        , reportUrl = commentAddress issue ident
        , reportBody = body
        }

-- | That input with the code of each delivered commit in a folder. GitHub
-- and the web have nothing here.
inputOnDisk :: [Text] -> [(Target, FilePath)] -> IO CheckInput
inputOnDisk report delivered = do
  (gh, _) <- answering (const (404, Null))
  input <- testInput gh report (map fst delivered)
  onDisk input delivered

-- | An input with the code of each of these delivered commits in a folder.
onDisk :: CheckInput -> [(Target, FilePath)] -> IO CheckInput
onDisk input delivered = do
  workspace <- localWorkspace "" [(targetRepo target, folder) | (target, folder) <- delivered]
  pure input{inputWorkspace = workspace}

-- | A delivered commit of acme/sdk, named in the report by its release.
sdk :: Target
sdk = Target{targetRepo = "acme/sdk", targetSha = "0123456789abcdef", targetHow = "release v1.0.0 named in the delivery report", targetGuessed = False, targetBeforeReport = True, targetAlsoNamed = []}

-- | The status and the sentence of a check.
outcome :: Check -> (Status, Text)
outcome check = (checkStatus check, checkDetail check)
