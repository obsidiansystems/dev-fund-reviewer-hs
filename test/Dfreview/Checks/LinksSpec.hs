-- | Tests of reading the addresses a report cites.
module Dfreview.Checks.LinksSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Either (isLeft)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Checks.Links (Cited (..), Place (..), amendsProposal, issueState, linkChecks, notCheckedDetail, notTried, placeAddress, pullCode, pullVerdict, reportLinks, untilDeadline, webFindings, wholeRepository)
import Dfreview.Checks.TestInput (checking, checkingCode, inputOnDisk, outcome)
import Dfreview.Checks.Url (LinkKind (..), classifyLink, isWeb, linkPath, linkRepo, linksInto, linksRepo, needsRefNames, normaliseUrl, pagesRepo, sectionOf, shortPullOf, shortPulls, splitRef, stripGit, threadOf, withoutSection)
import Dfreview.Config.Rules (check)
import Dfreview.GitHub (PullState (..))
import Dfreview.Http (Response (..))
import Dfreview.Markdown (Link (..))
import Dfreview.StandIn (Answers, Call (..), commentAddress, issueAddress, issueComment, milestoneIssue, pullAddress, recorded)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone (ReportComment (..), Target (..))
import Dfreview.Types.TestMilestone (openProposal)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

spec :: Spec
spec = do
  describe "classifyLink" classifyLinkSpec
  describe "sectionOf" $
    it "gives the name after the # with its percent escapes decoded, and none for a whole file, for lines of the source or for words that a browser marks" $ do
      let page = "https://github.com/acme/tool/blob/main/README.md"
      map (sectionOf . (page <>)) ["#%C3%BCber-uns", "?plain=1#l2-fees", "#quick-start:~:text=npm", "", "#", "#readme", "#README", "#readme-ov-file", "#Apache-2.0-1-ov-file", "#L10", "#L10-L20", "#L10C3-L12C5", "#:~:text=Quick%20start"]
        `shouldBe` [Just "über-uns", Just "l2-fees", Just "quick-start"] <> replicate 10 Nothing
  describe "withoutSection" $
    it "leaves out what an address names after the #, and keeps one that names nothing there" $
      map withoutSection ["https://github.com/acme/tool/pull/7#issuecomment-9", "https://acme.example/docs?lang=en"]
        `shouldBe` ["https://github.com/acme/tool/pull/7", "https://acme.example/docs?lang=en"]
  describe "normaliseUrl" $
    it "drops every slash at the end of an address, and none inside it" $
      map normaliseUrl ["https://acme.example/docs", "https://acme.example/docs/", "https://acme.example/docs//", "https://acme.example/docs/#fees"]
        `shouldBe` replicate 3 "https://acme.example/docs" <> ["https://acme.example/docs/#fees"]
  describe "isWeb" $
    it "takes an address that starts with http or https, in any letter case, and no mail address, path or text that only holds one" $
      filter isWeb ["https://acme.example/docs", "HTTP://acme.example", "mailto:alice@acme.example", "docs/https.md", "see https://acme.example"]
        `shouldBe` ["https://acme.example/docs", "HTTP://acme.example"]
  describe "linkRepo" $
    it "names the repository of an address on GitHub, and none for a file attached to a comment or a package page" $
      map (linkRepo . classifyLink) ["https://github.com/acme/widget/actions/runs/7", "https://github.com/acme/widget/compare/v1.0.0...v1.1.0", "https://github.com/acme/widget/wiki/Setup", "https://github.com/user-attachments/assets/0f1e2d3c-4b5a-4c6d-8e7f-0a1b2c3d4e5f", "https://www.npmjs.com/package/@acme/widget"]
        `shouldBe` [Just "acme/widget", Just "acme/widget", Just "acme/widget", Nothing, Nothing]
  describe "linkPath" $
    it "gives the path of a file or a folder on GitHub, and none for another page of a repository" $
      map (linkPath . classifyLink) ["https://github.com/acme/widget/blob/main/src/App.js#L3", "https://github.com/acme/widget/tree/main/docs", "https://github.com/acme/widget/pull/60"]
        `shouldBe` [Just "src/App.js", Just "docs", Nothing]
  describe "pagesRepo" $
    it "names the repository that publishes a project's GitHub Pages site, and none for the site of an account or for another address" $
      map pagesRepo ["https://acme.github.io/widget/", "https://ACME.github.io/widget/docs/setup.html", "https://acme.github.io/", "https://docs.acme.example/widget/"]
        `shouldBe` [Just "acme/widget", Just "acme/widget", Nothing, Nothing]
  describe "linksInto" $
    it "takes the links into a repository, its name in any letter case, and no others" $
      linksInto "acme/tool" ["https://github.com/Acme/Tool/issues/7", "https://github.com/acme/cli", "https://acme.example/tool"]
        `shouldBe` ["https://github.com/Acme/Tool/issues/7"]
  describe "linksRepo" $
    it "says whether one of the links goes into the repository" $
      map (linksRepo "acme/tool") [["https://acme.example/tool", "https://github.com/acme/tool"], ["https://github.com/acme/cli"], []]
        `shouldBe` [True, False, False]
  describe "splitRef" $ do
    it "ends a ref that holds a slash where the repository's branch ends" $
      splitRef True ["review", "issue-554-regressions"] ["review/issue-554-regressions"]
        `shouldBe` Right ("review/issue-554-regressions", "")
    it "takes a short commit hash for the ref when no branch or tag starts the path" $
      splitRef False ["0a1b2c3", "src", "Main.hs"] [] `shouldBe` Right ("0a1b2c3", "src/Main.hs")
    it "takes HEAD for the ref without a branch of that name" $
      splitRef False ["HEAD", "src", "Main.hs"] [] `shouldBe` Right ("HEAD", "src/Main.hs")
    it "leaves a file link's last part to the path, though a branch ends there" $
      splitRef False ["docs", "guide"] ["docs/guide"] `shouldBe` Right ("docs", "guide")
    it "does not split a path that more than one branch or tag starts" $
      splitRef False ["release", "v1", "docs", "guide.md"] ["release", "release/v1"]
        `shouldBe` Left "the bot cannot tell which branch or tag the link names: more than one fits"
    it "does not split a path with a \"..\" part, whatever branch starts it" $
      splitRef False ["main", "..", "src", "Main.hs"] ["main"] `shouldSatisfy` isLeft
    it "does not split a path that no branch, tag or commit hash starts, and gives that as the reason" $
      splitRef False ["feature", "src", "Main.hs"] ["feature-old"]
        `shouldBe` Left "the link names no branch, tag or commit of the repository"
  describe "needsRefNames" $ do
    it "reads no branches or tags where the address alone ends the ref" $
      map (needsRefNames False) [["main", "README.md"], ["0123456789abcdef0123456789abcdef01234567", "src", "Main.hs"], ["HEAD", "src", "Main.hs"], ["main", "src", "Main.hs"]]
        `shouldBe` [False, False, False, True]
    it "reads them for a folder link of two parts, since the ref may take both, and for no shorter one" $
      map (needsRefNames True) [["feature", "cli"], ["main"], []] `shouldBe` [True, False, False]
    it "reads none for a path with a \".\" or \"..\" part, which is not split" $
      map (needsRefNames False) [["main", ".", "src", "Main.hs"], ["main", "..", "src", "Main.hs"]] `shouldBe` [False, False]
  describe "placeAddress" $
    it "asks for a path at a ref, or for the ref's commit without one, with every special character escaped" $
      map (placeAddress . Place "acme/tool" "feature/x+y") ["docs/Präzision.md", ""]
        `shouldBe` ["repos/acme/tool/contents/docs/Pr%C3%A4zision.md?ref=feature%2Fx%2By", "repos/acme/tool/commits/feature%2Fx%2By"]
  describe "wholeRepository" $
    it "marks the check of a repository that GitHub shows, and leaves any other check as it is" $ do
      let shown = check Map.empty "MS-EVIDENCE" Pass "https://github.com/acme/tool/tree/release/1.2" "link opens"
          private = shown{checkStatus = Unverified, checkCode = Just MaybePrivate}
      map wholeRepository [shown, private] `shouldBe` [shown{checkCode = Just WholeRepository}, private]
  describe "notTried" $
    it "says of a deployment whose page opens that the review did not try it out, of a recording or a picture, on a site or in the delivered code, that it did not look at what it shows, and leaves the check of one that does not open and of any other page as it is" $ do
      let opens = check Map.empty "MS-EVIDENCE" Pass "https://app.acme.example/" "link opens"
          refused = opens{checkStatus = Unverified, checkDetail = "the page answered 503"}
          recording = opens{checkSubject = "https://youtu.be/dQw4w9WgXcQ"}
          picture = opens{checkSubject = "https://github.com/acme/tool/blob/main/docs/flow.png", checkDetail = "the path is in acme/tool at 0123456789ab"}
          other = opens{checkSubject = "https://acme.example/blog"}
          api = opens{checkDetail = "the address answers, and takes another kind of request (405)"}
      map (checkDetail . notTried ["https://app.acme.example"]) [opens, refused, recording, picture, recording{checkStatus = Fail, checkDetail = "the page is gone"}, other, api]
        `shouldBe` ["the page opens, but the review did not try out what runs there", "the page answered 503", "link opens, but the review did not look at what it shows", "the path is in acme/tool at 0123456789ab, but the review did not look at what it shows", "the page is gone", "link opens", checkDetail api]
  describe "reportLinks" $ do
    it "gives each address once, with or without a slash at its end, where the report cites it first" $
      map citedLink (reportLinks [postedOn 5 "The [tool](https://github.com/acme/tool) and the\n[docs](https://acme.example/docs/), see https://github.com/acme/tool/", postedOn 6 "https://acme.example/docs"])
        `shouldBe` [Link "https://github.com/acme/tool" "tool" 1, Link "https://acme.example/docs/" "docs" 2]
    it "keeps every line that cites an address, and when the last comment that cites it was posted or last changed" $
      [(citedText cited, citedAt cited) | cited <- reportLinks [(postedOn 5 "one https://acme.example/a"){reportEditedAt = Just (onDay 9)}, postedOn 7 "https://acme.example/b\n\ntwo https://acme.example/a", postedOn 8 "see https://acme.example/b"]]
        `shouldBe` [("one https://acme.example/a\ntwo https://acme.example/a\n", onDay 9), ("https://acme.example/b\nsee https://acme.example/b\n", onDay 8)]
    it "leaves out an address that the report only quotes" $
      map (linkUrl . citedLink) (reportLinks [postedOn 5 "> See https://acme.example/old\n\nIt is at https://acme.example/new"])
        `shouldBe` ["https://acme.example/new"]
    it "takes the pictures and recordings that the report embeds among its links, but no file attached on GitHub and no badge" $ do
      let report =
            [ "![a run](https://github.com/acme/tool/raw/v1.0.0/docs/run.gif)"
            , "The [tool](https://github.com/acme/tool) with its ![screen](https://acme.example/badges-page.png)"
            , "![Image](https://github.com/user-attachments/assets/0f1e2d3c-4b5a-4c6d-8e7f-0a1b2c3d4e5f)"
            , "![CI](https://github.com/acme/tool/actions/workflows/ci.yml/badge.svg) ![npm](https://img.shields.io/npm/v/@acme/tool)"
            , "<img width=\"600\" alt=\"the flow\" src=\"https://acme.example/flow.png\">"
            ]
      map (linkUrl . citedLink) (reportLinks [postedOn 5 (T.unlines report)])
        `shouldBe` ["https://github.com/acme/tool/raw/v1.0.0/docs/run.gif", "https://github.com/acme/tool", "https://acme.example/badges-page.png", "https://acme.example/flow.png"]

  describe "amendsProposal" $ do
    let amending proposal report = [linkUrl (citedLink cited) | cited <- reportLinks [postedOn 5 (T.unlines report)], amendsProposal proposal cited]
    it "takes a pull request of the Fund that a sentence on any line calls an amendment, and no other link of that sentence" $ do
      amending (Just openProposal) ["The [Amended scope](" <> pullAddress 31 <> ") of " <> pullAddress 12 <> " and " <> issueAddress 7 <> " is built in https://github.com/acme/tool/pull/60."]
        `shouldBe` [pullAddress 31]
      amending (Just openProposal) ["- " <> pullAddress 31 <> "/", "- The amendment is " <> pullAddress 31 <> "."] `shouldBe` [pullAddress 31 <> "/"]
    it "leaves out one that only another sentence, or none, calls so" $
      amending (Just openProposal) ["It builds on " <> pullAddress 33 <> ". The scope was amended.", "See " <> pullAddress 34] `shouldBe` []
    it "takes any number when no proposal was read" $
      amending Nothing ["The scope is as amended in " <> pullAddress 12] `shouldBe` [pullAddress 12]

  describe "linkChecks" $ do
    let opening report = checking linkChecks [report] []
        -- a GitHub that has this path and no other
        onlyAt path call = if callPath call == path then (200, object []) else (404, Null)
    it "looks up a link into the delivered code in its files, leaves a link it cannot read unverified, and checks no page of the Fund's own repository" $
      withSystemTempDirectory "dfreview-links" $ \folder -> do
        createDirectoryIfMissing True (folder </> "docs")
        writeFile (folder </> "README.md") ""
        writeFile (folder </> "docs" </> "guide.md") ""
        let expected =
              [ ("https://github.com/acme/tool/blob/main/README.md", [Pass])
              , ("https://github.com/acme/tool/tree/HEAD/docs", [Pass])
              , ("https://github.com/acme/tool/tree/main/docs", [Unverified])
              , ("https://github.com/acme/tool/blob/main/SETUP.md", [Fail])
              , ("https://github.com/acme/tool/blob/main/../README.md", [Unverified])
              , ("https://127.0.0.1/status", [Unverified])
              , ("https://github.com/canton-foundation/canton-dev-fund/wiki", [])
              ]
        checks <- linkChecks =<< inputOf folder (map fst expected)
        [(url, [checkStatus c | c <- checks, checkSubject c == url]) | (url, _) <- expected] `shouldBe` expected
    it "finds no package on a linked npm page when its only version came after the cutoff, and finds it without a cutoff" $ do
      let answer = recorded "{\"time\": {\"1.0.0\": \"2026-01-06T00:00:00.000Z\"}}"
          upTo cutoff = map outcome . fst <$> checking (\input -> linkChecks input{inputAsOf = cutoff}) ["See https://www.npmjs.com/package/@acme/sdk."] [] (const (200, answer))
      upTo (Just (UTCTime (fromGregorian 2026 1 5) 0)) `shouldReturn` [(Fail, "The delivery report cites a package page on npm, which has no such package.")]
      upTo Nothing `shouldReturn` [(Pass, "the package is on npm")]
    it "passes a link to a package that its registry has, and leaves one that names a version of it to the check of claimed versions, as that version may never have been published" $ do
      let answer = recorded "{\"time\": {\"1.0.0\": \"2026-01-03T00:00:00.000Z\"}}"
      (checks, _) <- checking linkChecks ["See https://www.npmjs.com/package/@acme/sdk and https://www.npmjs.com/package/@acme/sdk/v/1.2.0."] [] (const (200, answer))
      map outcome checks `shouldBe` [(Pass, "the package is on npm")]
    it "says how many files are attached to the report, as pictures or as links, and on which lines, opens none, and leaves out one that is only quoted" $ do
      let video = "https://github.com/user-attachments/assets/0f1e2d3c-4b5a-4c6d-8e7f-0a1b2c3d4e5f"
          picture = "<img alt=\"Image\" src=\"https://github.com/user-attachments/assets/7d9c1e52-1a2b-4c3d-9e8f-0a1b2c3d4e5f\" />"
          attached report = do
            (checks, paths) <- opening (T.unlines report) (const (404, Null))
            pure ([(checkStatus c, checkSubject c, checkDetail c) | c <- checks], paths)
      attached ["The demo:", video, "", "The screen: " <> picture, video]
        `shouldReturn` ([(Unverified, "2 attached files not opened", "See lines 2, 4 of the delivery report.")], [])
      attached [picture] `shouldReturn` ([(Unverified, "1 attached file not opened", "See line 1 of the delivery report.")], [])
      attached ["> " <> video] `shouldReturn` ([], [])
    it "says of a cited issue that it is open, and judges one that GitHub gives as a pull request as that" $ do
      let issue = milestoneIssue (UTCTime (fromGregorian 2026 1 4) 0) 60 "The widget fails."
          cited answer = do
            (checks, paths) <- opening "See https://github.com/acme/widget/issues/60." $ \call ->
              (200, if callPath call == "/repos/acme/widget/pulls/60" then mergedPull else answer)
            pure (map outcome checks, paths)
      cited issue `shouldReturn` ([(Pass, "the issue is open")], ["/repos/acme/widget/issues/60"])
      cited (withField "pull_request" (object []) issue)
        `shouldReturn` ([(Pass, "the pull request is merged")], ["/repos/acme/widget/issues/60", "/repos/acme/widget/pulls/60"])
    it "counts a cited issue and a cited pull request that were closed after the cutoff as open, and one closed by then or read without a cutoff as closed" $ do
      let closedOn8 = [("state", String "closed"), ("closed_at", String "2026-01-08T00:00:00Z")]
          answer call = (200, foldr (uncurry withField) (if "/pulls/" `T.isInfixOf` callPath call then mergedPull else milestoneIssue (UTCTime (fromGregorian 2026 1 4) 0) 60 "") closedOn8)
          upTo cutoff = map outcome . fst <$> checking (\input -> linkChecks input{inputAsOf = cutoff}) ["See https://github.com/acme/widget/issues/60 and https://github.com/acme/widget/pull/61."] [] answer
          closed = [(Pass, "the issue was closed on 2026-01-08, after the report cited it"), (Pass, "the pull request is merged, on 2026-01-08, after the report cited it")]
      upTo (Just (UTCTime (fromGregorian 2026 1 7) 0)) `shouldReturn` [(Pass, "the issue is open"), (Unverified, "not merged yet")]
      upTo (Just (UTCTime (fromGregorian 2026 1 8) 0)) `shouldReturn` closed
      upTo Nothing `shouldReturn` closed
    it "fails a cited issue GitHub does not have, and leaves it unverified when its repository does not show or GitHub answers 500" $ do
      let opened answer = do
            (checks, paths) <- opening "Fixed in [issue 3](https://github.com/acme/widget/issues/3)." answer
            pure ([(checkStatus c, checkCode c) | c <- checks], paths)
          issue = "/repos/acme/widget/issues/3"
      opened (onlyAt "/repos/acme/widget") `shouldReturn` ([(Fail, Just Absent)], [issue, "/repos/acme/widget"])
      opened (const (404, Null)) `shouldReturn` ([(Unverified, Just MaybePrivate)], [issue, "/repos/acme/widget"])
      opened (const (500, Null)) `shouldReturn` ([(Unverified, Nothing)], [issue])
    it "says who posted a cited comment and when, on the Fund's repository too, and opens no issue or pull request there" $ do
      let posted = issueComment (UTCTime (fromGregorian 2026 1 4) 0) 7 99 "adopter-one" "We use it."
      (checks, paths) <- opening (T.unlines [commentAddress 7 99, "https://github.com/acme/widget/pull/3#issuecomment-98", issueAddress 7, "https://github.com/canton-foundation/canton-dev-fund/pull/8"]) (const (200, posted))
      map outcome checks `shouldBe` replicate 2 (Pass, "the comment is by @adopter-one, posted on 2026-01-04")
      paths `shouldBe` ["/repos/canton-foundation/canton-dev-fund/issues/comments/99", "/repos/acme/widget/issues/comments/98"]
    it "fails a cited comment GitHub does not have in a repository it shows, and leaves a pull request it does not have unverified" $ do
      (checks, paths) <- opening "See https://github.com/acme/widget/issues/3#issuecomment-99 and https://github.com/acme/widget/pull/60" (onlyAt "/repos/acme/widget")
      [(checkStatus c, checkCode c) | c <- checks] `shouldBe` [(Fail, Just Absent), (Unverified, Nothing)]
      paths `shouldBe` ["/repos/acme/widget/issues/comments/99", "/repos/acme/widget", "/repos/acme/widget/pulls/60", "/repos/acme/widget"]
    it "leaves a link to a repository that GitHub does not show, or to a pull request in one, unverified, as it may be private" $ do
      let hidden report = do
            (checks, paths) <- opening report (const (404, Null))
            pure ([(checkStatus c, checkCode c) | c <- checks], paths)
      hidden "The code is at https://github.com/acme/widget" `shouldReturn` ([(Unverified, Just MaybePrivate)], ["/repos/acme/widget"])
      hidden "Fixed in https://github.com/acme/widget/pull/60" `shouldReturn` ([(Unverified, Just MaybePrivate)], ["/repos/acme/widget/pulls/60", "/repos/acme/widget"])
    it "passes a cited pull request that was merged, which GitHub gives as closed" $ do
      (checks, paths) <- opening "Fixed in [#60](https://github.com/acme/widget/pull/60)." (const (200, mergedPull))
      map outcome checks `shouldBe` [(Pass, "the pull request is merged")]
      paths `shouldBe` ["/repos/acme/widget/pulls/60"]
    it "says whether the pull request that the report calls an amendment to the proposal was merged, and opens no other of the Fund" $ do
      (checks, paths) <- opening ("The scope is as amended in " <> pullAddress 8 <> ". It builds on " <> pullAddress 9) (const (200, mergedPull))
      map outcome checks `shouldBe` [(Pass, "the pull request is merged")]
      paths `shouldBe` ["/repos/canton-foundation/canton-dev-fund/pulls/8"]
    it "reads a pull request the report cites on two lines once, and passes one closed without merging where either line says so" $ do
      let citations = ["Fixed in https://github.com/acme/widget/pull/60", "https://github.com/acme/widget/pull/60 was closed unmerged."]
      forM_ [citations, reverse citations] $ \cited -> do
        (checks, paths) <- opening (T.unlines cited) (const (200, closedPull))
        [(checkStatus c, checkLine c) | c <- checks] `shouldBe` [(Pass, Just 1)]
        paths `shouldBe` ["/repos/acme/widget/pulls/60"]
    it "counts an address once towards the read limit, however often the report cites it" $ do
      (checks, _) <- opening (T.unlines (replicate 81 "https://github.com/acme/widget/pull/60")) (const (200, mergedPull))
      map checkStatus checks `shouldBe` [Pass]
    it "opens the first 80 addresses of a report that links more, and says how many it left out" $ do
      let numbers = map (T.pack . show) [1 .. 82 :: Int]
      (checks, paths) <- opening (T.unlines (map ("https://github.com/acme/widget/pull/" <>) numbers)) (const (200, mergedPull))
      paths `shouldBe` map ("/repos/acme/widget/pulls/" <>) (take 80 numbers)
      map outcome (drop 80 checks) `shouldBe` [(Unverified, "2 links of the delivery report were not checked, past the read limit.")]
    it "passes a link to a CI run that GitHub has" $ do
      (checks, paths) <- opening "The tests pass in [CI](https://github.com/acme/widget/actions/runs/7)." (onlyAt "/repos/acme/widget/actions/runs/7")
      (map outcome checks, paths) `shouldBe` ([(Pass, "link opens")], ["/repos/acme/widget/actions/runs/7"])
    it "opens the page of a linked comparison, and fails one that GitHub does not have in a repository it shows" $ do
      let page = "/acme/widget/compare/v1.0.0...v1.1.0"
          opened answer = do
            (checks, paths) <- opening ("See [all changes](https://github.com" <> page <> ").") answer
            pure ([(checkStatus c, checkCode c) | c <- checks], paths)
      opened (onlyAt page) `shouldReturn` ([(Pass, Nothing)], [page])
      opened (onlyAt "/repos/acme/widget") `shouldReturn` ([(Fail, Just Absent)], [page, "/repos/acme/widget"])
    it "leaves a page of another kind that does not open unverified, as it may need a sign-in, fails one that shows the repository's code, and says when GitHub does not show the repository" $ do
      let opened page answer = do
            (checks, _) <- opening ("See [this page](https://github.com" <> page <> ").") answer
            pure [(checkStatus c, checkCode c, checkDetail c) | c <- checks]
          stack = "/acme/widget/stack/7"
      opened stack (onlyAt stack) `shouldReturn` [(Pass, Nothing, "link opens")]
      opened stack (onlyAt "/repos/acme/widget") `shouldReturn` [(Unverified, Just SignIn, "the page did not open without a sign-in")]
      opened "/acme/widget/raw/main/setup.sh" (onlyAt "/repos/acme/widget") `shouldReturn` [(Fail, Just Absent, "The delivery report cites it, but GitHub does not have it.")]
      opened stack (const (404, Null)) `shouldReturn` [(Unverified, Just MaybePrivate, "GitHub does not show this repository; it may be private.")]
    it "passes a link to a tag that has no release, whose page GitHub shows all the same" $ do
      (checks, paths) <- opening "Released as [v1.2.0](https://github.com/acme/widget/releases/tag/v1.2.0)." (onlyAt "/repos/acme/widget/git/ref/tags/v1.2.0")
      map checkStatus checks `shouldBe` [Pass]
      paths `shouldBe` ["/repos/acme/widget/releases/tags/v1.2.0", "/repos/acme/widget/git/ref/tags/v1.2.0"]
    it "asks where the ref of a branch link ends, and looks its path up there in a repository the review does not deliver" $ do
      (checks, paths) <- opening "Built on [the guide](https://github.com/acme/widget/blob/feature/cli/docs/guide.md)." $ \call -> case callPath call of
        "/repos/acme/widget/git/matching-refs/heads/feature" -> (200, recorded "[{\"ref\": \"refs/heads/feature/cli\"}]")
        "/repos/acme/widget/git/matching-refs/tags/feature" -> (200, recorded "[]")
        "/repos/acme/widget/contents/docs/guide.md?ref=feature%2Fcli" -> (200, object [])
        _ -> (404, Null)
      map outcome checks `shouldBe` [(Pass, "link opens")]
      paths `shouldBe` ["/repos/acme/widget/git/matching-refs/heads/feature", "/repos/acme/widget/git/matching-refs/tags/feature", "/repos/acme/widget/contents/docs/guide.md?ref=feature%2Fcli"]
    it "fails a page that is not found at a public address, and reads no page at a link-local one" $ do
      (checks, paths) <- opening "The [guide](https://93.184.216.34/guide) and [metadata](https://169.254.169.254/latest/meta-data)." (const (404, Null))
      map outcome checks
        `shouldBe` [(Fail, "The delivery report cites it, but the page was not found (404); it may be deleted or need a sign-in."), (Unverified, "the address is not a public one: https://169.254.169.254/latest/meta-data")]
      paths `shouldBe` ["/guide"]
    it "says that the review did not try out what runs at a page that the report calls live, also on another line than the first that cites it, and not of any other page" $ do
      (checks, _) <- opening "The [app](https://93.184.216.34/app) and the [blog](https://93.184.216.34/blog).\n\nThe app is live at https://93.184.216.34/app/." (const (200, Null))
      map outcome checks `shouldBe` [(Pass, "the page opens, but the review did not try out what runs there"), (Pass, "link opens")]
    it "fails a video that is not there, and leaves a post that X does not give unverified, though the page of each opens" $ do
      (checks, _) <- opening "The [demo](https://www.youtube.com/watch?v=gone) and the [news](https://x.com/acme/status/123)." $ \call -> (if "/oembed?" `T.isPrefixOf` callPath call then 404 else 200, Null)
      map outcome checks `shouldBe` [(Fail, "The delivery report cites it, but the page was not found (404); it may be deleted or need a sign-in."), (Unverified, "X gave no post for this address (404)")]
    it "looks a path that the delivered commit lacks up on the link's own branch, as the last push before the report left it" $ do
      let pushes = toJSON [push "ffff111122223333444455556666777788889999" 6, push pushedSha 4]
          answer status call = if "/activity?" `T.isInfixOf` callPath call then (200, pushes) else (status, Null)
          onBranch status = do
            (checks, paths) <- checksWith [] (answer status) ["https://github.com/acme/tool/blob/main/audit.pdf"]
            paths `shouldBe` ["/repos/acme/tool/activity?ref=refs%2Fheads%2Fmain&per_page=100", "/repos/acme/tool/contents/audit.pdf?ref=" <> pushedSha]
            pure [(checkStatus c, checkCode c, checkDetail c) | c <- checks]
      onBranch 200 `shouldReturn` [(Unverified, Nothing, "the path is not in acme/tool at 0123456789ab, but main had it when the report cited it, at commit aaaabbbbcccc")]
      onBranch 404 `shouldReturn` [(Fail, Just Absent, "The delivery report names this path, which is not in acme/tool at 0123456789ab.")]
      onBranch 500 `shouldReturn` [(Unverified, Nothing, "the path is not in acme/tool at 0123456789ab; whether main had it when the report cited it could not be read: GitHub answered 500")]
    it "looks such a path up on a branch whose name holds a slash" $ do
      let answer call = (200, if "/git/matching-refs/" `T.isInfixOf` callPath call then recorded "[{\"ref\": \"refs/heads/release/1.2\"}]" else toJSON [push (targetSha tool) 4])
      (_, paths) <- checksWith [] answer ["https://github.com/acme/tool/blob/release/1.2/audit.pdf"]
      paths `shouldBe` ["/repos/acme/tool/git/matching-refs/heads/release", "/repos/acme/tool/git/matching-refs/tags/release", "/repos/acme/tool/activity?ref=refs%2Fheads%2Frelease%2F1.2&per_page=100"]
    it "looks such a path up on the default branch for HEAD, and leaves it unverified where GitHub does not say which branch that is" $ do
      let atHead answer = checksWith [] answer ["https://github.com/acme/tool/blob/HEAD/audit.pdf"]
      (_, paths) <- atHead (\call -> (200, if callPath call == "/repos/acme/tool" then object ["default_branch" .= ("trunk" :: Text)] else recorded "[]"))
      paths `shouldBe` ["/repos/acme/tool", "/repos/acme/tool/activity?ref=refs%2Fheads%2Ftrunk&per_page=100"]
      (checks, _) <- atHead (const (500, Null))
      map outcome checks `shouldBe` [(Unverified, "the path is not in acme/tool at 0123456789ab; whether the default branch had it when the report cited it could not be read: GitHub answered 500")]
    it "asks GitHub nothing for such a path whose link names a whole commit hash" $ do
      (checks, paths) <- checksWith [] (const (200, toJSON [push pushedSha 4])) ["https://github.com/acme/tool/blob/" <> pushedSha <> "/audit.pdf"]
      (map checkStatus checks, paths) `shouldBe` ([Fail], [])
    it "fails such a path where the branch held the delivered commit or GitHub records no push to it, and leaves it unverified where GitHub does not say what the branch held" $ do
      let lacking = (Fail, "The delivery report names this path, which is not in acme/tool at 0123456789ab.")
          unknown why = (Unverified, "the path is not in acme/tool at 0123456789ab; whether main had it when the report cited it could not be read: " <> why)
      forM_
        [ (200, toJSON [push (targetSha tool) 4], lacking)
        , (200, recorded "[]", lacking)
        , (404, Null, lacking)
        , (500, Null, unknown "GitHub answered 500")
        , (200, toJSON [push pushedSha 6], unknown "GitHub's record of pushes does not reach back that far")
        ]
        $ \(status, pushes, expected) -> do
          (checks, paths) <- checksWith [] (const (status, pushes)) ["https://github.com/acme/tool/blob/main/audit.pdf"]
          (status, pushes, map outcome checks, length paths) `shouldBe` (status, pushes, [expected], 1)
    it "leaves a link unverified when the delivered README, or the Markdown file it names, has no such section, and looks the section up in that file on the link's own branch, as the last push before the report left it" $
      forM_ [("", "the default branch"), ("/tree/main", "main"), ("/blob/main/README.md", "main")] $ \(page, branch) -> do
        let sections onBranch = fmap fst . checksWith [("README.md", "# Tool\n\n## Quick start\n")] (answer onBranch) . map (("https://github.com/acme/tool" <> page) <>)
            answer onBranch call = case callPath call of
              "/repos/acme/tool" -> (200, object ["default_branch" .= ("main" :: Text)])
              "/repos/acme/tool/activity?ref=refs%2Fheads%2Fmain&per_page=100" -> (200, toJSON [push pushedSha 4])
              path | path == "/acme/tool/" <> pushedSha <> "/README.md" -> onBranch
              _ -> (404, Null)
            lacking = "the section is not in README.md of acme/tool at 0123456789ab"
        forM_
          [ ((200, String "## Upgrade"), lacking <> ", but " <> branch <> " had it when the report cited it, at commit aaaabbbbcccc")
          , ((200, String "## Quick start"), lacking)
          , ((404, Null), lacking)
          , ((500, Null), lacking <> "; whether " <> branch <> " had it when the report cited it could not be read: GitHub answered 500")
          ]
          $ \(onBranch, expected) -> do
            missing <- sections onBranch ["#upgrade"]
            (page, [(checkStatus c, checkCode c, checkDetail c) | c <- missing]) `shouldBe` (page, [(Unverified, Nothing, expected)])
        others <- sections (404, Null) ["#quick-start", "#readme", ""]
        (page, map checkStatus others) `shouldBe` (page, [Pass, Pass, Pass])
    it "asks GitHub nothing for a section whose link names a whole commit hash" $ do
      (checks, paths) <- checksWith [("README.md", "# Tool")] (const (200, String "## Upgrade")) ["https://github.com/acme/tool/blob/" <> pushedSha <> "/README.md#upgrade"]
      (map outcome checks, paths) `shouldBe` ([(Unverified, "the section is not in README.md of acme/tool at 0123456789ab")], [])
    it "passes a link to a section where the file could not be read, is no Markdown or is not in a delivered commit" $ do
      let pages = ["acme/tool/blob/main/guide.md", "acme/tool/blob/main/notes.txt", "acme/tool", "acme/cli"]
      (checks, _) <- checksWith [("guide.md", "\0"), ("notes.txt", "Notes")] (const (200, Null)) ["https://github.com/" <> page <> "#upgrade" | page <- pages]
      map checkStatus checks `shouldBe` [Pass, Pass, Pass, Pass]
  describe "stripGit" $
    it "leaves out the ending of a clone address, and keeps a name without one" $
      map stripGit ["widget.git", "widget"] `shouldBe` ["widget", "widget"]
  describe "shortPulls" $
    it "finds a pull request or an issue written as owner/repo#7, and none in an address or a path, nor a number alone" $
      shortPulls "Merged as acme/widget#7 and (Beta/app.js#12), see https://github.com/acme/widget#9, docs/a/b#3 and #5."
        `shouldBe` ["acme/widget#7", "Beta/app.js#12"]
  describe "shortPullOf" $
    it "names the pull request or the issue of an address, also of one of its tabs and of its changes, and nothing for another page" $ do
      map (shortPullOf . ("https://github.com/Acme/widget/" <>)) ["pull/7", "pull/7/files", "pull/7.diff", "pull/7.patch", "pull/7#issuecomment-9", "issues/7"]
        `shouldBe` replicate 6 (Just "acme/widget#7")
      map shortPullOf ["https://github.com/acme/widget", "https://github.com/acme/widget/commit/0123456789ab.diff", "https://team.example/acme/widget/pull/7"]
        `shouldBe` replicate 3 Nothing

  describe "threadOf" $
    it "gives the repository as the address writes it, and the number, and nothing for another page" $
      map (threadOf . ("https://github.com/Acme/widget/" <>)) ["pull/7.patch?full_index=1", "issues/7#issuecomment-9", "commit/0123456789ab.patch"]
        `shouldBe` [Just ("Acme/widget", 7), Just ("Acme/widget", 7), Nothing]

  describe "untilDeadline" $
    it "acts on each item before the deadline, and leaves those it comes to at the deadline or later" $ do
      ticks <- newIORef 0
      let clock = atomicModifyIORef' ticks (\now -> (now + 1, now))
      untilDeadline clock 2 (pure . T.toUpper) ["a", "b", "c", "d"] `shouldReturn` (["c", "d"], ["A", "B"])
  describe "notCheckedDetail" $
    it "says whether the read limit, the time for links or both left links out" $ do
      notCheckedDetail 3 0 `shouldBe` "3 links of the delivery report were not checked, past the read limit."
      notCheckedDetail 0 1 `shouldBe` "1 link of the delivery report was not checked, past the ten minutes the links are given."
      notCheckedDetail 3 2 `shouldBe` "5 links of the delivery report were not checked, past the read limit or the ten minutes the links are given."
  describe "pullVerdict" $ do
    let verdictOn = pullVerdict (onDay 10)
        fixedIn = verdictOn "Fixed in [#60](https://github.com/acme/tool/pull/60)."
    it "fails a pull request closed without merging before the report's last change, though its line calls it merged" $
      verdictOn "Merged in [#60](https://github.com/acme/tool/pull/60)." PullClosed (Just (onDay 5))
        `shouldBe` (Fail, "The delivery report cites a pull request that was closed without being merged on 2026-10-05, before the report's last change.")
    it "passes one merged after the report was posted, and says when" $
      fixedIn PullMerged (Just (onDay 15))
        `shouldBe` (Pass, "the pull request is merged, on 2026-10-15, after the report cited it")
    it "passes one merged by the time the report was posted, or at a time GitHub does not give" $
      map (fixedIn PullMerged) [Just (onDay 10), Nothing]
        `shouldBe` replicate 2 (Pass, "the pull request is merged")
    it "says of an open one that it is not merged yet" $
      fixedIn PullOpen Nothing `shouldBe` (Unverified, "not merged yet")
    it "does not fail one closed after the report was posted, which was open then" $
      verdictOn "Two fixes are open: [#60](https://github.com/acme/tool/pull/60)." PullClosed (Just (onDay 15))
        `shouldBe` (Unverified, "closed without merging on 2026-10-15, after the report cited it")
    it "does not fail one closed without merging when GitHub gives no time for the close" $
      fst (fixedIn PullClosed Nothing) `shouldBe` Unverified
    it "passes one closed without merging where its line says so" $
      fst (verdictOn "On [#60](https://github.com/acme/tool/pull/60) the maintainers asked for another source. That PR was closed unmerged." PullClosed (Just (onDay 5)))
        `shouldBe` Pass
    it "reads each word for a close without merging in any letter case, and only as a whole word" $
      map (\word -> fst (verdictOn ("[#60](https://github.com/acme/tool/pull/60) is " <> word <> ".") PullClosed (Just (onDay 10)))) ["Closed", "unmerged", "NOT MERGED", "superseded", "declined", "rejected", "abandoned", "disclosed"]
        `shouldBe` replicate 7 Pass <> [Fail]
  describe "pullCode" $
    it "tells one closed without merging and one merged after the day of the report, and says nothing of one merged later on that day or of any other" $
      map (uncurry (pullCode (onDay 10))) [(PullClosed, Just (onDay 5)), (PullMerged, Just (onDay 11)), (PullMerged, Just (onDay 10){utctDayTime = 72000}), (PullMerged, Nothing), (PullOpen, Nothing)]
        `shouldBe` [Just ClosedUnmerged, Just MergedAfterReport, Nothing, Nothing, Nothing]
  describe "issueState" $
    it "says whether a cited issue is open, and when it was closed, after the report was posted where it was" $
      map (uncurry (issueState (onDay 10))) [(True, Nothing), (False, Just (onDay 5)), (False, Just (onDay 10)), (False, Just (onDay 15)), (False, Nothing)]
        `shouldBe` ["the issue is open", "the issue was closed on 2026-10-05", "the issue was closed on 2026-10-10", "the issue was closed on 2026-10-15, after the report cited it", "the issue is closed; GitHub gives no time for the close"]
  describe "webFindings" $ do
    let link = Link "https://example.org/moved" "the page" 1
        moved = Response{responseStatus = 200, responseBody = "", responseCut = False, responseUrl = "https://elsewhere.example/page", responseContentType = "text/html"}
    it "gives the check the address that answered after redirects, and keeps the cited one as its subject" $ do
      input <- checkInput
      [(checkSubject c, checkUrl c) | c <- webFindings input link (Right moved)]
        `shouldBe` [("https://example.org/moved", Just "https://elsewhere.example/page")]
    it "passes a page that opens or takes another kind of request, fails one that is not found or gone and leaves any other unverified, each at the address that answered" $ do
      input <- checkInput
      forM_ [(200, Pass, Nothing), (401, Unverified, Just SignIn), (403, Unverified, Nothing), (404, Fail, Just Absent), (405, Pass, Nothing), (410, Fail, Just Absent), (500, Unverified, Nothing)] $ \(status, verdict, code) ->
        [(status, checkStatus c, checkCode c, checkUrl c) | c <- webFindings input link (Right moved{responseStatus = status})]
          `shouldBe` [(status, verdict, code, Just "https://elsewhere.example/page")]
    it "says of a page that answered 403 that a browser may still open it, of one that answered 401 that it asks for a sign-in, and of one that answered 404 that it may need one or be deleted" $ do
      input <- checkInput
      [checkDetail c | status <- [401, 403, 404, 405, 410], c <- webFindings input link (Right moved{responseStatus = status})]
        `shouldBe` [ "the page asks for a sign-in"
                   , "the page refused the read (403); a browser may still open it"
                   , "The delivery report cites it, but the page was not found (404); it may be deleted or need a sign-in."
                   , "the address answers, and takes another kind of request (405)"
                   , "The delivery report cites it, but the page is gone."
                   ]
    it "leaves a page that could not be read unverified, at the address the report cites" $ do
      input <- checkInput
      [(checkStatus c, checkDetail c, checkUrl c) | c <- webFindings input link (Left "the connection timed out")]
        `shouldBe` [(Unverified, "the connection timed out", Just "https://example.org/moved")]

classifyLinkSpec :: Spec
classifyLinkSpec = do
  it "reads a repository page" $
    classifyLink "https://github.com/acme/tool"
      `shouldBe` LinkRepo "acme/tool"
  it "reads a GitHub address whose host is written with capitals, with www. or without" $ do
    classifyLink "https://GitHub.com/acme/tool"
      `shouldBe` LinkRepo "acme/tool"
    classifyLink "https://www.GitHub.com/acme/tool"
      `shouldBe` LinkRepo "acme/tool"
  it "reads a GitHub address whose owner or name holds an escaped slash as a web page" $ do
    classifyLink "https://github.com/acme%2Ftool/widget/pull/7"
      `shouldBe` LinkWeb
    classifyLink "https://github.com/acme/tool%2Fwidget/issues/comments/99"
      `shouldBe` LinkWeb
  it "reads a clone address, which ends in .git, as the repository's page" $
    classifyLink "https://github.com/acme/tool.git"
      `shouldBe` LinkRepo "acme/tool"
  it "reads a file at a ref, with its path" $
    classifyLink "https://github.com/acme/tool/blob/main/src/Main.hs"
      `shouldBe` LinkBlob "acme/tool" "main" "src/Main.hs"
  it "reads the host without case" $
    classifyLink "https://GitHub.com/acme/tool/blob/main/src/Main.hs"
      `shouldBe` LinkBlob "acme/tool" "main" "src/Main.hs"
  it "reads a folder at a ref" $
    classifyLink "https://github.com/acme/tool/tree/v1.0.0/docs"
      `shouldBe` LinkTree "acme/tool" "v1.0.0" "docs"
  it "reads a file's path without the query, its escapes decoded" $
    classifyLink "https://github.com/acme/tool/blob/main/docs/My%20Guide.md?plain=1#L10"
      `shouldBe` LinkBlob "acme/tool" "main" "docs/My Guide.md"
  it "decodes each escape of a file's path once, and keeps as written a + and a name that does not decode to UTF-8" $
    map (classifyLink . ("https://github.com/acme/tool/blob/main/docs/" <>)) ["r%C3%A9sum%C3%A9.md", "a%2520b.md", "c++.md", "%FF.md"]
      `shouldBe` map (LinkBlob "acme/tool" "main" . ("docs/" <>)) ["résumé.md", "a%20b.md", "c++.md", "%FF.md"]
  it "reads a file link with no path and a folder link with no ref as pages of the repository" $
    map classifyLink ["https://github.com/acme/tool/blob/main", "https://github.com/acme/tool/tree"]
      `shouldBe` [LinkPage "acme/tool", LinkPage "acme/tool"]
  it "reads a commit" $
    classifyLink "https://github.com/acme/tool/commit/abc1234"
      `shouldBe` LinkCommit "acme/tool" "abc1234"
  it "reads a release tag" $
    classifyLink "https://github.com/acme/tool/releases/tag/v1.2.0"
      `shouldBe` LinkRelease "acme/tool" "v1.2.0"
  it "reads a release tag that holds a slash whole, escaped or not" $
    map classifyLink ["https://github.com/acme/tool/releases/tag/cli/v1.2.0", "https://github.com/acme/tool/releases/tag/cli%2Fv1.2.0"]
      `shouldBe` replicate 2 (LinkRelease "acme/tool" "cli/v1.2.0")
  it "reads a page of GitHub or of a package registry without its query" $
    map classifyLink ["https://github.com/acme/tool?tab=readme-ov-file", "https://github.com/acme/tool/pull/60?diff=split", "https://www.npmjs.com/package/left-pad?activeTab=versions"]
      `shouldBe` [LinkRepo "acme/tool", LinkPull "acme/tool" 60, LinkNpm "left-pad"]
  it "reads a pull request" $
    classifyLink "https://github.com/acme/tool/pull/17"
      `shouldBe` LinkPull "acme/tool" 17
  it "reads an issue" $
    classifyLink "https://github.com/acme/tool/issues/3"
      `shouldBe` LinkIssue "acme/tool" 3
  it "reads an issue comment by its fragment" $
    classifyLink "https://github.com/acme/tool/issues/3#issuecomment-99"
      `shouldBe` LinkIssueComment "acme/tool" 99
  it "reads an actions run" $
    classifyLink "https://github.com/acme/tool/actions/runs/12345"
      `shouldBe` LinkActionRun "acme/tool" 12345
  it "reads a comparison with its two versions, whose names can hold a slash, an @ or a plus, escaped or not, and without its query" $
    map (classifyLink . ("https://github.com/acme/tool/compare/" <>)) ["v1.0.0...v1.1.0?expand=1", "cli/v1.0.0...cli%2Fv1.1.0", "%40acme/tool%401.0.0...@acme/tool@1.1.0", "v1.0.0+1...v1.0.0%2B2"]
      `shouldBe` map (LinkCompare "acme/tool") ["v1.0.0...v1.1.0", "cli/v1.0.0...cli/v1.1.0", "@acme/tool@1.0.0...@acme/tool@1.1.0", "v1.0.0+1...v1.0.0+2"]
  it "reads another page of a repository, and a comparison whose address steps up the path, as a page and not as the repository" $
    map classifyLink ["https://github.com/acme/tool/wiki/Setup", "https://github.com/acme/tool/compare", "https://github.com/acme/tool/compare/../%2e%2e/other"]
      `shouldBe` replicate 3 (LinkPage "acme/tool")
  it "skips a file attached to a comment, whose address names no repository" $
    classifyLink "https://github.com/user-attachments/assets/0f1e2d3c-4b5a-4c6d-8e7f-0a1b2c3d4e5f"
      `shouldBe` LinkSkip "a file attached to a GitHub comment"
  it "reads a scoped npm page with its version" $
    classifyLink "https://www.npmjs.com/package/@acme/tool/v/1.2.3"
      `shouldBe` LinkNpm "@acme/tool"
  it "reads an unscoped npm page" $
    classifyLink "https://www.npmjs.com/package/left-pad"
      `shouldBe` LinkNpm "left-pad"
  it "reads a crate page" $
    classifyLink "https://crates.io/crates/serde"
      `shouldBe` LinkCrates "serde"
  it "reads a PyPI project page" $
    classifyLink "https://pypi.org/project/requests"
      `shouldBe` LinkPypi "requests"
  it "leaves other addresses as web pages" $
    classifyLink "https://example.com/report"
      `shouldBe` LinkWeb
  it "skips a mailto link" $
    classifyLink "mailto:someone@example.com"
      `shouldBe` LinkSkip "a mailto link"
  it "skips an anchor into the same page" $
    classifyLink "#the-delivery"
      `shouldBe` LinkSkip "an anchor into the same page"
  it "reads a comment on the Fund's own issue, where attestations are often posted" $
    classifyLink "https://github.com/canton-foundation/canton-dev-fund/issues/12#issuecomment-345"
      `shouldBe` LinkIssueComment "canton-foundation/canton-dev-fund" 345

-- | What the checks are given: no rules, no report and no delivered code.
checkInput :: IO CheckInput
checkInput = inputOnDisk [] []

-- | What the checks are given when acme/tool is delivered, its files in a
-- folder, and the delivery report links these addresses. GitHub and the web
-- have nothing here.
inputOf :: FilePath -> [Text] -> IO CheckInput
inputOf folder cited =
  inputOnDisk [T.unlines cited] [(tool, folder)]

-- | The checks of the links in these lines of a report that delivers acme/tool
-- with these files, when GitHub answers so, and the paths it was asked for.
checksWith :: [(FilePath, Text)] -> Answers -> [Text] -> IO ([Check], [Text])
checksWith files answer cited = checkingCode linkChecks [T.unlines cited] [(tool, files)] answer

-- | The delivered commit of acme/tool.
tool :: Target
tool = Target{targetRepo = "acme/tool", targetSha = "0123456789abcdef0123456789abcdef01234567", targetHow = "", targetGuessed = False, targetBeforeReport = True, targetAlsoNamed = []}

-- | Another commit of acme/tool.
pushedSha :: Text
pushedSha = "aaaabbbbccccddddeeeeffff0000111122223333"

-- | A push that left a branch at this commit on a day of January 2026, as
-- GitHub records it.
push :: Text -> Int -> Value
push sha d = object ["after" .= sha, "timestamp" .= UTCTime (fromGregorian 2026 1 d) 0]

-- | GitHub's answer for pull request 60 of acme/widget, merged the day
-- before the delivery report.
mergedPull :: Value
mergedPull =
  recorded "{\"number\": 60, \"title\": \"Fix the widget\", \"state\": \"closed\", \"user\": {\"login\": \"grantee-one\"}, \"created_at\": \"2026-01-03T00:00:00Z\", \"closed_at\": \"2026-01-04T00:00:00Z\", \"merged_at\": \"2026-01-04T00:00:00Z\", \"head\": {\"ref\": \"fix\", \"sha\": \"abc0123456789abcdef0123456789abcdef01234\"}, \"base\": {\"ref\": \"main\"}, \"html_url\": \"https://github.com/acme/widget/pull/60\"}"

-- | That pull request, closed without merging.
closedPull :: Value
closedPull = withField "merged_at" Null mergedPull

-- | A JSON object with this value in this field.
withField :: KeyMap.Key -> Value -> Value -> Value
withField name value = \case
  Object fields -> Object (KeyMap.insert name value fields)
  other -> other

-- | A comment of the delivery report, posted on a day of October 2026.
postedOn :: Int -> Text -> ReportComment
postedOn d body = ReportComment{reportId = 0, reportAuthor = "acme", reportCreatedAt = onDay d, reportEditedAt = Nothing, reportUrl = "", reportBody = body}

-- | Midnight of a day of October 2026.
onDay :: Int -> UTCTime
onDay d = UTCTime (fromGregorian 2026 10 d) 0
