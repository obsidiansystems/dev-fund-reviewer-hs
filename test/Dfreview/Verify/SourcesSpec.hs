-- | The logs of the test runs that a run folder keeps: those it holds with
-- the sha256 the host signed. Which pages of the Fund a review leaves out,
-- what one with a cutoff reads, which releases of a repository count, which
-- Scan a setting names, and which paths the bot may ask it for.
module Dfreview.Verify.SourcesSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), object, (.=))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Agent.Canned (facts)
import Dfreview.Environment (withVariable)
import Dfreview.GitHub (GhError (..))
import Dfreview.Json (sha256Hex)
import Dfreview.Page (Page (..))
import Dfreview.Page.TestPage (textPage)
import Dfreview.Registry (Published (..))
import Dfreview.StandIn (asking, recorded)
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..))
import Dfreview.Verify.Sources (Release (..), Sources (..), configuredScan, isScanPath, keptLogs, otherFundPage, publishedReleases, sourcesAsOf)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

-- | The bytes a run wrote to its log.
logged :: ByteString
logged = "test one\ntest two\n"

-- | Run @ident@ and its log @ident.log@, which the test host signed with
-- this sha256.
run :: Text -> Text -> RunRecord
run ident digest =
  RunRecord
    { recordId = ident
    , recordRepo = "acme/widget"
    , recordSha = "a1b2c3"
    , recordCommand = "cargo test"
    , recordStatus = Pass
    , recordDetail = "the project's own command exited 0"
    , recordExit = Just 0
    , recordTimedOut = False
    , recordNetwork = Offline
    , recordTests = Nothing
    , recordLog = Just LogFile{logName = ident <> ".log", logBytes = BS.length logged, logSha256 = digest}
    }

-- | Sources that hold no file and read no page.
sources :: Sources
sources =
  Sources
    { sourceFiles = const Nothing
    , sourceUnread = const Nothing
    , sourceFile = \_ _ -> pure (Left "not read")
    , sourceSearch = \_ _ -> pure []
    , sourcePage = \_ -> pure (Left "not read")
    , sourceVersions = \_ _ -> pure (Right [])
    , sourceReleases = \_ -> pure (Right [])
    , sourceGitHub = \_ -> pure (Left "not read")
    , sourceScan = \_ -> pure (Left "not read")
    , sourceLog = \_ -> pure Nothing
    }

spec :: Spec
spec = do
  describe "keptLogs" $ do
    it "keeps a log the run folder holds with the sha256 the host signed, and not one it lacks or one with other bytes; a run that did not start has no log" $
      withSystemTempDirectory "dfreview-sources" $ \dir -> do
        createDirectoryIfMissing True (dir </> "logs")
        BS.writeFile (dir </> "logs" </> "a1.log") logged
        BS.writeFile (dir </> "logs" </> "a2.log") logged
        keptLogs dir [run "a1" (sha256Hex logged), run "a2" (sha256Hex "other bytes"), run "a3" (sha256Hex logged), (run "a4" ""){recordLog = Nothing}]
          `shouldReturn` ["a1.log"]

    it "keeps no log whose name leads out of the folder of logs" $
      withSystemTempDirectory "dfreview-sources" $ \dir -> do
        createDirectoryIfMissing True (dir </> "logs")
        BS.writeFile (dir </> "final.json") logged
        keptLogs dir [(run "a1" ""){recordLog = Just LogFile{logName = "../final.json", logBytes = BS.length logged, logSha256 = sha256Hex logged}}]
          `shouldReturn` []

  describe "otherFundPage" $ do
    it "names a page that can show another issue, pull request or discussion of the Fund, on any host and however the address is spelled, and an address of GitHub's API that names no other repository"
      $ forM_
        [ "https://github.com/canton-foundation/canton-dev-fund/issues/7"
        , "https://www.GitHub.com/Canton-Foundation/canton-dev-fund/pull/7.diff"
        , "https://github.com/canton-foundation/canton-dev-fund/Issues/7"
        , "https://github.com:443/canton-foundation/canton-dev-fund/pulls/7/files"
        , "https://reader@github.com./canton-foundation/canton-dev-fund.git/pull/7"
        , "https://github.com//canton-foundation/canton-dev-fund//discussions/7?sort=new#top"
        , "https://github.com/canton-foundation/canton%2Ddev-fund/%70ull/7"
        , "https://github.com/acme/../canton-foundation/canton-dev-fund/issues/7"
        , "https://github.com/canton-foundation/canton-dev-fund/issues?q=is%3Aissue+milestone+in%3Atitle"
        , "https://github.com/canton-foundation/canton-dev-fund/labels/gitvote%2Fpassed"
        , "https://github.com/orgs/canton-foundation/projects/5"
        , "https://github.com/search?q=repo%3Aacme%2Fwidget+repo%3Acanton-foundation%2Fcanton-dev-fund&type=issues"
        , "https://patch-diff.githubusercontent.com/raw/canton-foundation/canton-dev-fund/pull/7.diff"
        , "https://web.archive.org/web/2026/https://github.com/canton-foundation/canton-dev-fund/issues/7"
        , "https://web.archive.org/web/2026/https://github.com/search?q=repo%3Acanton-foundation%2Fcanton-dev-fund&type=issues"
        , "https://web.archive.org/web/2026/https://api.github.com/repositories/7/issues/7"
        , "https://web.archive.org/web/2026/https://api.github.com:443/repositories/7/issues/7"
        , "https://cache.example/page?url=https%3A%2F%2Fgithub.com%2Fcanton-foundation%2Fcanton-dev-fund%2Fissues%2F7"
        , "https://cache.example/page?url=https%3A%2F%2Fgithub.com%2Fsearch%3Fq%3Drepo%253Acanton-foundation%252Fcanton-dev-fund%26type%3Dissues"
        , "https://cache.example/page?https://github.com/canton-foundation/canton-dev-fund/issues/7"
        , "https://api.github.com:443/repos/canton-foundation/canton-dev-fund/issues/42"
        , "https://api.github.com/repositories/7/issues/7"
        , "https://api.github.com/search/issues?q=repo:canton-foundation/canton-dev-fund"
        ]
      $ \url -> (url, otherFundPage facts url) `shouldNotBe` (url, Nothing)
    it "names neither the review's own thread nor the repository's first page, files and runs, and no page of another repository"
      $ forM_
        [ "https://github.com/canton-foundation/canton-dev-fund/issues/42#issuecomment-1"
        , "https://github.com/canton-foundation/canton-dev-fund/blob/main/issues/7"
        , "https://github.com/canton-foundation/canton-dev-fund?tab=readme-ov-file"
        , "https://web.archive.org/web/2026/https://github.com/canton-foundation/canton-dev-fund"
        , "https://web.archive.org/web/2026/https://raw.githubusercontent.com/canton-foundation/canton-dev-fund/main/README.md"
        , "https://cache.example/page?url=https%3A%2F%2Fgithub.com%2Fcanton-foundation%2Fcanton-dev-fund%2Fissues%2F42%23issuecomment-1"
        , "https://github.com/canton-foundation/canton-dev-fund/actions/runs/7"
        , "https://raw.githubusercontent.com/canton-foundation/canton-dev-fund/main/README.md"
        , "https://api.github.com/repos/acme/canton-dev-fund/issues/7"
        , "https://github.com/acme/canton-dev-fund/issues/7"
        ]
      $ \url -> (url, otherFundPage facts url) `shouldBe` (url, Nothing)

  describe "sourcesAsOf" $ do
    let on dayOfMonth = UTCTime (fromGregorian 2026 1 dayOfMonth) 0
        cutoff = Just (on 6)
        reading opened asOf url answered =
          let answers = sources{sourcePage = \_ -> pure (Right (textPage answered "read")), sourceGitHub = \path -> pure (maybe (Left "not found") Right (lookup path opened))}
           in fmap pageText <$> sourcePage (sourcesAsOf facts asOf answers) url
        link = "https://link.example/a"
        answering asOf = reading [] asOf link
        thread = ("https://github.com/canton-foundation/canton-dev-fund/" <>)
    it "reads no issue, pull request or discussion of the Fund under a cutoff, also not the review's own, and its files as without one" $ do
      traverse (answering cutoff . thread) ["issues/42", "pull/7", "discussions/9"]
        `shouldReturn` replicate 3 (Left "it can show what was written in the Fund's repository after the cutoff")
      answering cutoff (thread "blob/main/README.md") `shouldReturn` Right "read"
    it "gives the reason why a page could not be read" $
      fmap (fmap pageText) (sourcePage (sourcesAsOf facts cutoff sources) link) `shouldReturn` Left "not read"
    it "reads an issue or a pull request of another repository under a cutoff only when GitHub says that it was opened by then" $ do
      let opened = [("repos/acme/sdk/issues/6", at "2026-01-06T00:00:00Z"), ("repos/acme/sdk/issues/7", at "2026-01-07T00:00:00Z"), ("repos/acme/sdk/issues/8", object [])]
          at time = object ["created_at" .= (time :: Text)]
          elsewhere = map ("https://github.com/acme/sdk/" <>)
          later = Left "it was opened after the cutoff"
      traverse (reading opened cutoff link) (elsewhere ["issues/6", "pull/6#issuecomment-1", "issues/7", "pull/7/files", "pull/7.patch", "issues/8", "issues/9", "wiki"])
        `shouldReturn` [ Right "read"
                       , Right "read"
                       , later
                       , later
                       , later
                       , Left "GitHub's answer does not say when it was opened"
                       , Left "not found"
                       , Right "read"
                       ]
      reading opened cutoff "https://github.com/acme/sdk/pull/7.diff" "https://patch-diff.githubusercontent.com/raw/acme/sdk/pull/7.diff" `shouldReturn` later
      traverse (reading opened Nothing link) (elsewhere ["issues/7", "issues/9"]) `shouldReturn` replicate 2 (Right "read")
    it "reads the review's own thread without a cutoff, and no other one to which a link elsewhere leads" $ do
      answering Nothing (thread "issues/42") `shouldReturn` Right "read"
      answering Nothing (thread "issues/7") `shouldNotReturn` Right "read"
    it "leaves out a package version published after the cutoff, and reads every version without a cutoff" $ do
      let early = Published "1.0.0" (on 5)
          late = Published "1.1.0" (on 7)
          versions asOf = sourceVersions (sourcesAsOf facts asOf sources{sourceVersions = \_ _ -> pure (Right [early, late])}) Npm "@acme/sdk"
      versions cutoff `shouldReturn` Right [early]
      versions Nothing `shouldReturn` Right [early, late]
    it "leaves out a release published after the cutoff but keeps its tag, which has no time, and reads every release without a cutoff" $ do
      let early = Release{releaseTag = "v1.0.0", releaseAt = Just (on 5), releaseIsRelease = True}
          late = early{releaseTag = "v1.1.0", releaseAt = Just (on 7)}
          tag = Release{releaseTag = "v1.1.0", releaseAt = Nothing, releaseIsRelease = False}
          releases asOf = sourceReleases (sourcesAsOf facts asOf sources{sourceReleases = \_ -> pure (Right [early, late, tag])}) "acme/sdk"
      releases cutoff `shouldReturn` Right [early, tag]
      releases Nothing `shouldReturn` Right [early, late, tag]

  describe "publishedReleases" $
    it "gives the releases GitHub lists and leaves out a draft, or gives GitHub's answer when it lists none of them" $ do
      let listed answer = fst <$> asking (const answer) (`publishedReleases` "acme/sdk")
      listed (200, recorded "[{\"tag_name\": \"v1.1.0\", \"published_at\": null, \"draft\": true}, {\"tag_name\": \"v1.0.0\", \"published_at\": \"2026-01-05T00:00:00Z\", \"draft\": false}]")
        `shouldReturn` Right [Release{releaseTag = "v1.0.0", releaseAt = Just (UTCTime (fromGregorian 2026 1 5) 0), releaseIsRelease = True}]
      listed (404, Null) `shouldReturn` Left GhNotFound

  describe "configuredScan" $
    it "takes an empty or blank setting, or a slash alone, for no Scan, and an address without the blanks around it and its closing slash" $
      mapM (\setting -> withVariable "DFREVIEW_SCAN_URL" setting configuredScan) ["", " ", "/", " https://scan.example/api/scan/ "]
        `shouldReturn` [Nothing, Nothing, Nothing, Just "https://scan.example/api/scan"]

  describe "isScanPath" $ do
    let longest = "/v0/" <> T.replicate 296 "a"
    it "takes a versioned path of at most 300 characters, percent codes included" $
      filter (not . isScanPath) ["/v0/dso", "/v2/updates/1220ab", "/v0/entries/DSO%3A%3a1220", longest] `shouldBe` []
    it "refuses any other, such as one with a line end, a letter outside ASCII or a step up the tree in any spelling" $
      filter isScanPath ["", "/dso", "/v0/", longest <> "a", "/v0/dso\n", "@elsewhere.example/\n/v0/dso", "/v0/ds\x43e", "/v0/100%", "/v0/../a", "/v0/%2e%2E/a", "/v0/%252e%252e/a"]
        `shouldBe` []
