-- | What a consumer notices of 'Dfreview.Checks.Delivered': what the
-- report cites, and which citation the review delivers.
module Dfreview.Checks.DeliveredSpec (spec) where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.Aeson (Value (..), eitherDecode, object, toJSON, (.=))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Dfreview.Checks.Delivered (BranchHead (..), CitedRef (..), GuessedBranch (..), ResolvedRef (..), ShownBy (..), branchAt, chooseRef, citedRefs, citedTarget, deliveredTarget, foundCited, guessedTarget, headAtReport, nameRelease, noSuchRef, publishedVersions, pushShows, pushedHead, pushesTo, sectionsOf, statedRefs, suiteBeforeReport, taggedNames, unlinkedVersions, unreadTarget, versionsWithoutV, whyGuessed)
import Dfreview.Checks.TestInput (outcome)
import Dfreview.Config.Rules (check)
import Dfreview.GitHub (GhError (..), readAnswer)
import Dfreview.StandIn (Call (..), answering, answeringPages, asking, recorded)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone (NamedCommit (..), ReportComment (..), Target (..))
import Dfreview.Verify.Sources (Release (..))
import System.Timeout (timeout)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn, shouldSatisfy)

-- | A test time, or the epoch-like fallback when the text is not one.
at :: Text -> UTCTime
at text = fromMaybe (UTCTime (fromGregorian 2000 1 1) 0) (iso8601ParseM (T.unpack text))

spec :: Spec
spec = do
  describe "citedRefs" $ do
    it "takes a release tag from a release link and a version from the text" $ do
      let refs = cites "acme/sdk" ["https://github.com/acme/sdk/releases/tag/v1.2.0"] "Released v1.3.0 of https://github.com/acme/sdk today."
      map citedRefName refs `shouldBe` ["v1.2.0", "v1.3.0"]

    it "reads the repository's name in a link without case" $
      map citedRefName (cites "acme/sdk" ["https://github.com/Acme/SDK/releases/tag/v1.2.0"] "Released v1.3.0 of https://github.com/Acme/SDK today.") `shouldBe` ["v1.2.0", "v1.3.0"]

    it "takes a version of the text only for the repositories linked in its section, from a heading to the next" $ do
      let report =
            T.unlines
              [ "**Repo:** https://github.com/acme/sdk"
              , ""
              , "## Templates"
              , ""
              , "Both templates are tagged `v1.0.0`."
              , ""
              , "- https://github.com/acme/ui"
              , ""
              , "## Acceptance criteria"
              , ""
              , "- Templates tagged `v1.0.0`."
              ]
      map citedRefName (cites "acme/ui" [] report) `shouldBe` ["v1.0.0"]
      map citedRefName (cites "acme/sdk" [] report) `shouldBe` []

    it "takes a version from a tree link" $ do
      let refs = cites "acme/sdk" ["https://github.com/acme/sdk/tree/v1.2.3"] ""
      map citedRefName refs `shouldBe` ["v1.2.3"]

    it "takes a version of two numbers from a tree link and a blob link, but no branch such as 1.12.x or release/1.2" $
      map (\ref -> map citedRefName (cites "acme/sdk" ["https://github.com/acme/sdk/" <> ref] "")) ["tree/v1.2", "blob/1.2-rc.1/README.md", "tree/1.12.x", "tree/1.2.X", "tree/release/1.2"]
        `shouldBe` [["v1.2"], ["1.2-rc.1"], [], [], []]

    it "takes a sha from a commit link and from a blob link" $ do
      let refs =
            cites
              "acme/sdk"
              [ "https://github.com/acme/sdk/commit/abc0123456789abcdef0123456789abcdef01234"
              , "https://github.com/acme/sdk/blob/def0123456789/src/Main.hs"
              ]
              ""
      map citedRefName refs
        `shouldBe` ["abc0123456789abcdef0123456789abcdef01234", "def0123456789"]

    it "keeps the first spelling of a ref named twice" $ do
      let refs =
            cites
              "acme/sdk"
              ["https://github.com/acme/sdk/releases/tag/v1.2.0", "https://github.com/acme/sdk/tree/v1.2.0"]
              ""
      map citedRefName refs `shouldBe` ["v1.2.0"]

    it "leaves out a version that is part of an address, a package or a file name" $ do
      let refs = cites "acme/sdk" [] "In https://github.com/acme/sdk, see https://example.com/v1.2.3 and @acme/pkg@v1.2.3 and file v1.2.3.tar.gz."
      map citedRefName refs `shouldBe` []

    it "leaves out a link into another repository" $
      map citedRefName (cites "acme/sdk" ["https://github.com/acme/cli/releases/tag/v2.0.0"] "") `shouldBe` []

    it "takes a pre-release and a build whole, as v1.2.0-rc.1, and leaves out a file name with one and a longer number" $ do
      map citedRefName (cites "acme/sdk" [] "https://github.com/acme/sdk is tagged v1.2.0-rc.1 and v1.2.0+build.5.") `shouldBe` ["v1.2.0-rc.1", "v1.2.0+build.5"]
      map citedRefName (cites "acme/sdk" [] "https://github.com/acme/sdk is tagged, see v1.2.0-rc.1.tar.gz and v1.2.0.1.") `shouldBe` []

    it "leaves out a file name with forty hyphens after its version" $
      map citedRefName (cites "acme/sdk" [] ("https://github.com/acme/sdk is tagged, see v1.2.0" <> T.replicate 40 "-a" <> ".zip.")) `shouldBe` []

    it "leaves out a version right after a product's name, as Canton v3.5.7, a name behind hyphens or with a letter outside ASCII too, but not one after the first word of a sentence" $
      map citedRefName (cites "acme/sdk" [] "The SDK at https://github.com/acme/sdk runs against Canton v3.5.7, --Splice v0.4.0 and Élan v2.0.0. In v1.2.0 it is tagged.")
        `shouldBe` ["v1.2.0"]

    it "takes a version after the first word of a heading, a nested list item, a ticked box, a table row, a line in bold, a sentence in bold and a sentence after a question mark" $
      forM_ ["## Release v1.2.0", "  - Released v1.2.0", "1) Released v1.2.0", "- [x] Released v1.2.0", "| Release v1.2.0 | out |", "**Release v1.2.0**", "It is out. **Release v1.2.0** is tagged.", "Is it out? Release v1.2.0 is."] $ \line ->
        (line, map citedRefName (cites "acme/sdk" [] (line <> "\n\nhttps://github.com/acme/sdk"))) `shouldBe` (line, ["v1.2.0"])

    -- Ten seconds is far above what one walk over the text takes, and below
    -- what a walk from each line or each capital to the last would take.
    it "reads a version below thirty thousand blank lines, and after a word of two hundred thousand capitals and dots, in a time that grows with the text" $
      forM_ [T.replicate 30000 "\n", T.replicate 100000 "A." <> " "] $ \before ->
        timeout 10000000 (evaluate (length (cites "acme/sdk" [] (before <> "https://github.com/acme/sdk is tagged v1.2.0.")))) `shouldReturn` Just 1

  describe "versionsWithoutV" $
    it "takes a version the report's words cite for the repository without its leading v, with the citation's words, but not one a release link cites too" $ do
      let report = "The SDK at https://github.com/acme/sdk is tagged v1.1.0 and released as v1.2.0."
          cited = cites "acme/sdk" ["https://github.com/acme/sdk/releases/tag/v1.2.0"] report
      versionsWithoutV "acme/sdk" (sectionsOf report) cited `shouldBe` [CitedRef "1.1.0" "tag v1.1.0"]

  describe "unlinkedVersions" $ do
    it "takes a version of a section that links no repository, with the v and without, and none of a section that links one" $ do
      let report =
            T.unlines
              [ "All repositories are tagged `v1.0.0`."
              , ""
              , "## SDK"
              , ""
              , "The SDK at https://github.com/acme/sdk is tagged v1.1.0."
              ]
      unlinkedVersions (sectionsOf report) `shouldBe` [CitedRef "v1.0.0" "tag v1.0.0", CitedRef "1.0.0" "tag v1.0.0"]

    it "takes a version of a section that links only other sites, which is a citation for no repository, and takes one that two sections give once" $ do
      let report = "Tagged v1.0.0, see https://docs.acme.dev/guide for the steps.\n\n## Templates\n\nBoth are tagged v1.0.0."
      unlinkedVersions (sectionsOf report) `shouldBe` [CitedRef "v1.0.0" "tag v1.0.0", CitedRef "1.0.0" "tag v1.0.0"]
      cites "acme/sdk" [] report `shouldBe` []

  describe "publishedVersions" $ do
    it "takes a version with no leading v that a paragraph linking the repository says is published, with the v and without" $
      publishedVersions "acme/kit" "The kit is at https://github.com/acme/kit. Three libraries are published to npm (0.4.0):"
        `shouldBe` [CitedRef "v0.4.0" "version 0.4.0", CitedRef "0.4.0" "version 0.4.0"]

    it "leaves out a version of a paragraph that links another repository, and one after a product's name" $ do
      let report =
            T.unlines
              [ "The kit is at https://github.com/acme/kit. Three libraries are published to npm (0.4.0)."
              , ""
              , "The node is at https://github.com/acme/node, published to npm and run against Canton 3.5.7."
              ]
      publishedVersions "acme/node" report `shouldBe` []

    it "takes a version after the first word of a line, a heading, a list item or a sentence, which may be any word, as Version in Version 0.4.0" $ do
      let found = [CitedRef "v0.4.0" "version 0.4.0", CitedRef "0.4.0" "version 0.4.0"]
      publishedVersions "acme/kit" "The kit is at https://github.com/acme/kit. Version 0.4.0 of it is published." `shouldBe` found
      publishedVersions "acme/kit" "The kit at https://github.com/acme/kit is out! Version 0.4.0 is tagged." `shouldBe` found
      publishedVersions "acme/kit" "The kit is at https://github.com/acme/kit.\n- Released 0.4.0 to npm." `shouldBe` found
      publishedVersions "acme/kit" "## Version 0.4.0\nThe kit at https://github.com/acme/kit is published." `shouldBe` found

    it "leaves out a version after a line of blanks, which ends the paragraph too" $
      publishedVersions "acme/kit" "The kit, published, is at https://github.com/acme/kit.\n  \nThe node is at 0.4.0." `shouldBe` []

    it "takes a version the paragraph gives twice once" $
      publishedVersions "acme/kit" "Version 0.4.0 of https://github.com/acme/kit is published. Install 0.4.0 from npm."
        `shouldBe` [CitedRef "v0.4.0" "version 0.4.0", CitedRef "0.4.0" "version 0.4.0"]

    it "leaves out a version of a paragraph that says nothing is published, released or tagged, and one that is part of an address, a package, a file name, a pre-release or a longer number" $ do
      publishedVersions "acme/kit" "**Repo:** https://github.com/acme/kit\n**Release:** every library is at `0.4.0`." `shouldBe` []
      publishedVersions "acme/kit" "The kit, https://github.com/acme/kit, is published: see https://example.com/0.4.0, @acme/kit@0.4.0, kit-0.4.0.tgz, 0.4.0-beta.1 and 0.4.0.1." `shouldBe` []

  describe "taggedNames" $ do
    let tagged = taggedNames "acme/sdk" . sectionsOf
        named text = map citedRefName (tagged (text <> "\n\nhttps://github.com/acme/sdk"))
    it "takes a version of two numbers, or of three with no v, that follows tag, tagged or release with only marks, as or version between, with the v and without" $ do
      tagged "Release 1.2 of https://github.com/acme/sdk is out." `shouldBe` [CitedRef "v1.2" "version 1.2", CitedRef "1.2" "version 1.2"]
      map named ["It is tagged as `v1.2`.", "**Release:** version 1.2", "| Tags | v1.2 |", "### Releases\n\n**1.2.0** is out."] `shouldBe` replicate 3 ["v1.2", "1.2"] <> [["v1.2.0", "1.2.0"]]

    it "takes each tag of a list after one of these words, not only the first, until a word other than and comes" $
      map named ["Tags: `v1.0` and `v1.1`.", "### Releases\n\n- 1.0\n- 1.1", "Tagged `sdk-2026-10`, `sdk-2026-11`.", "Release 1.2 needs Node 22.14."]
        `shouldBe` [["v1.0", "1.0", "v1.1", "1.1"], ["v1.0", "1.0", "v1.1", "1.1"], ["sdk-2026-10", "sdk-2026-11"], ["v1.2", "1.2"]]

    it "takes a name in code after these words as it is written, a hash as a commit, but none outside code, with no digit, or with a letter outside ASCII" $ do
      tagged "https://github.com/acme/sdk is tagged `sdk-2026-11`." `shouldBe` [CitedRef "sdk-2026-11" "tag sdk-2026-11"]
      map citedRefHow (tagged "Releases `def0123456789` and `20261120` of https://github.com/acme/sdk are out.") `shouldBe` ["commit def012345678", "tag 20261120"]
      map named ["Released as `@acme/sdk@1.2.0`.", "Tag: `v1.2-rc.1`", "It is tagged sdk-2026-11.", "We tagged `main` today.", "It is tagged `sdk-2026-é`."] `shouldBe` [["@acme/sdk@1.2.0"], ["v1.2-rc.1"], [], [], []]

    it "takes neither the version of a tool, nor one in an address, nor one of a section that links another repository" $ do
      map named ["It is built with Node 22.14 and Go 1.25.", "22.14 is the Node version.", "It is at https://github.com/acme/sdk/tree/release/1.2 today."] `shouldBe` [[], [], []]
      tagged "Release 1.2 of https://github.com/acme/cli is out." `shouldBe` []

  describe "statedRefs" $
    it "takes a cited version without its v, a version a paragraph states, one after a word such as release and one of a section that links no repository, each name once and none the report cites" $ do
      let report =
            T.unlines
              [ "The SDK at https://github.com/acme/sdk is tagged v1.1.0. Versions 1.1.0 and 0.9.0 are published to npm. Release 1.2 is out too."
              , ""
              , "## Templates"
              , ""
              , "Both are tagged v2.0.0."
              ]
      statedRefs "acme/sdk" report (sectionsOf report) (cites "acme/sdk" [] report)
        `shouldBe` [ CitedRef "1.1.0" "tag v1.1.0"
                   , CitedRef "v0.9.0" "version 0.9.0"
                   , CitedRef "0.9.0" "version 0.9.0"
                   , CitedRef "v1.2" "version 1.2"
                   , CitedRef "1.2" "version 1.2"
                   , CitedRef "v2.0.0" "tag v2.0.0"
                   , CitedRef "2.0.0" "tag v2.0.0"
                   ]

  describe "chooseRef" $ do
    it "takes the newest citation whose commit was made by the report" $ do
      let older = pick "v1.0.0" "aaa" (at "2026-01-01T00:00:00Z")
          newer = pick "v1.2.0" "bbb" (at "2026-01-03T00:00:00Z")
          after = pick "v1.4.0" "ccc" (at "2026-01-10T00:00:00Z")
          chosen = chooseRef (at "2026-01-05T00:00:00Z") [newer, after, older]
      fmap (citedRefName . resolvedCited) chosen `shouldBe` Just "v1.2.0"

    it "takes nothing when every citation was made after the report" $
      chooseRef (at "2026-01-05T00:00:00Z") [pick "v1.4.0" "ccc" (at "2026-01-10T00:00:00Z")] `shouldBe` Nothing

  describe "noSuchRef" $ do
    it "takes GitHub's 404, and its 422 for a name that is no commit, for no such tag or commit" $
      map noSuchRef [GhNotFound, GhStatus 422 "No commit found for SHA: v1.4.0"] `shouldBe` [True, True]

    it "takes any other answer for a lookup that failed" $
      map noSuchRef [GhStatus 502 "Bad Gateway", GhFailed "ResponseTimeout"] `shouldBe` [False, False]

  describe "foundCited" $
    it "keeps a cited tag that the repository has without its leading v, and not a version the report only states" $ do
      let stated = ResolvedRef (CitedRef "0.4.0" "version 0.4.0") "ddd" (at "2026-01-03T00:00:00Z")
          bare = ResolvedRef (CitedRef "1.1.0" "tag v1.1.0") "ccc" (at "2026-01-03T00:00:00Z")
      foundCited [CitedRef "v1.1.0" "tag v1.1.0"] [stated, bare] `shouldBe` [bare]

  describe "whyGuessed" $ do
    let cited = [CitedRef "v1.4.0" "tag v1.4.0"]

    it "says when the report names no tag or commit" $
      whyGuessed "acme/sdk" [] [] `shouldSatisfy` T.isInfixOf "names no tag or commit"

    it "says when the repository has none of the tags or commits the report names" $
      whyGuessed "acme/sdk" cited [] `shouldBe` "The delivery report names tag v1.4.0, which acme/sdk does not have."

    it "says when the named commit was made after the report" $
      whyGuessed "acme/sdk" cited [pick "v1.4.0" "ccc" (at "2026-01-10T00:00:00Z")]
        `shouldBe` "The delivery report names tag v1.4.0, but the commit there was made after the report."

    it "names a cited version once when the repository has it with the v and without, made after the report" $
      whyGuessed "acme/sdk" cited [pick "v1.4.0" "ccc" (at "2026-01-10T00:00:00Z"), ResolvedRef (CitedRef "1.4.0" "tag v1.4.0") "ddd" (at "2026-01-11T00:00:00Z")]
        `shouldBe` "The delivery report names tag v1.4.0, but the commit there was made after the report."

  describe "citedTarget" $ do
    it "leaves the check unverified and names the other citation when that one could not be looked up, whether or not GitHub shows the chosen one" $ do
      let said shownBy = outcome (snd (citedTarget Map.empty "acme/sdk" unread (pick "v1.2.0" "bbb" (at "2026-01-03T00:00:00Z")) (Right shownBy)))
          other = " The delivery report also names tag v1.4.0, which could not be looked up in acme/sdk, so a later version may be the delivered one: GitHub answered 502: Bad Gateway"
      said (Just GitHubRecords)
        `shouldBe` (Unverified, "tag v1.2.0 of acme/sdk is commit bbb, and GitHub's own records show it was there by the report's last change." <> other)
      said Nothing
        `shouldBe` (Unverified, "tag v1.2.0 of acme/sdk is commit bbb, but only the commit's own date, which anyone can set, shows it was there by the report's last change." <> other)

    it "gives the commit of a tag, and says a commit once that the report names by its hash" $ do
      let inWords cited = (targetHow target, checkDetail refCheck)
            where
              (target, refCheck) = citedTarget Map.empty "acme/sdk" [] (ResolvedRef cited "0123456789abcdef" (at "2026-01-03T00:00:00Z")) (Right (Just GitHubRecords))
      inWords (CitedRef "v1.2.0" "tag v1.2.0")
        `shouldBe` ("tag v1.2.0 named in the delivery report", "tag v1.2.0 of acme/sdk is commit 0123456789ab, and GitHub's own records show it was there by the report's last change.")
      inWords (CitedRef "0123456" "commit 0123456")
        `shouldBe` ("named in the delivery report", "The delivery report names commit 0123456789ab of acme/sdk, and GitHub's own records show it was there by the report's last change.")

    it "says that only the commit's own date shows it, and leaves the check unverified, when GitHub's records do not" $ do
      let said cited = outcome (snd (citedTarget Map.empty "acme/sdk" [] (ResolvedRef cited "0123456789abcdef" (at "2026-01-03T00:00:00Z")) (Right Nothing)))
          byDate = ", but only the commit's own date, which anyone can set, shows it was there by the report's last change."
      said (CitedRef "v1.2.0" "tag v1.2.0") `shouldBe` (Unverified, "tag v1.2.0 of acme/sdk is commit 0123456789ab" <> byDate)
      said (CitedRef "0123456" "commit 0123456") `shouldBe` (Unverified, "The delivery report names commit 0123456789ab of acme/sdk" <> byDate)

    it "says why GitHub's records of the commit could not be read, and leaves the check unverified, also beside another citation that could not be looked up" $ do
      let said others = (targetBeforeReport target, outcome refCheck)
            where
              (target, refCheck) = citedTarget Map.empty "acme/sdk" others (pick "v1.2.0" "bbb" (at "2026-01-03T00:00:00Z")) (Left (GhStatus 500 ""))
          notRead = "tag v1.2.0 of acme/sdk is commit bbb, but the review could not read all of GitHub's records of it, so it is not known whether it was there by the report's last change: GitHub answered 500."
      said [] `shouldBe` (False, (Unverified, notRead))
      said unread
        `shouldBe` (False, (Unverified, notRead <> " The delivery report also names tag v1.4.0, which could not be looked up in acme/sdk, so a later version may be the delivered one: GitHub answered 502: Bad Gateway"))
      outcome (snd (citedTarget Map.empty "acme/sdk" [] (ResolvedRef (CitedRef "0123456" "commit 0123456") "0123456789abcdef" (at "2026-01-03T00:00:00Z")) (Left (GhStatus 500 ""))))
        `shouldBe` (Unverified, "The delivery report names commit 0123456789ab of acme/sdk, but the review could not read all of GitHub's records of it, so it is not known whether it was there by the report's last change: GitHub answered 500.")

  describe "unreadTarget" $ do
    it "says the delivered version is not known when a citation could not be looked up" $
      checkDetail (snd (unreadTarget Map.empty "acme/sdk" unread))
        `shouldBe` "The delivery report names tag v1.4.0, which could not be looked up in acme/sdk, so the delivered version is not known and its code was not checked: GitHub answered 502: Bad Gateway"

    it "names a version once when it could be looked up with neither spelling" $
      checkDetail (snd (unreadTarget Map.empty "acme/sdk" [(CitedRef "v0.4.0" "version 0.4.0", "GitHub answered 502: Bad Gateway"), (CitedRef "0.4.0" "version 0.4.0", "GitHub answered 502: Bad Gateway")]))
        `shouldBe` "The delivery report names version 0.4.0, which could not be looked up in acme/sdk, so the delivered version is not known and its code was not checked: GitHub answered 502: Bad Gateway"

  describe "suiteBeforeReport" $ do
    it "finds a check suite in GitHub's answer that was created by the time of the report" $
      fmap (suiteBeforeReport (at "2026-01-05T00:00:00Z")) (eitherDecode suites) `shouldBe` Right True

    it "finds none when every check suite was created after the report" $
      fmap (suiteBeforeReport (at "2026-01-02T00:00:00Z")) (eitherDecode suites) `shouldBe` Right False

  describe "headAtReport" $ do
    let beforePushes = at "2026-01-01T12:00:00Z"
        lastCommit = (200, recorded ("[{\"sha\": \"" <> whole "aaa" <> "\", \"commit\": {\"committer\": {\"date\": \"2026-01-01T00:00:00Z\"}}}]"))
        listing commits call
          | "/commits?until=" `T.isInfixOf` callPath call = commits
          | otherwise = widget (404, Null) call

    it "takes the commit that the last push by the report left on the default branch, or else the last one that GitHub lists up to then, which no push shows, and none when GitHub lists none or its list cannot be read" $ do
      let headAt (reportAt, commits) = fst <$> asking (listing commits) (\gh -> headAtReport gh "acme/widget" Nothing reportAt)
      mapM headAt [(posted, lastCommit), (beforePushes, lastCommit), (beforePushes, (200, recorded "[]")), (beforePushes, (500, Null))]
        `shouldReturn` [Right (Just (BranchHead pushedSha (DefaultBranch (Just "main")) True True posted)), Right (Just (BranchHead (whole "aaa") (DefaultBranch (Just "main")) False False beforePushes)), Right Nothing, Left (GhStatus 500 "")]

    it "shows that the last commit GitHub lists was there by the report when GitHub created a check suite for it by then, but not when the suite came later" $ do
      let checkedAt created call
            | "/check-suites" `T.isInfixOf` callPath call = (200, object ["check_suites" .= [object ["created_at" .= (created :: Text)]]])
            | otherwise = listing lastCommit call
          shownBy created = fmap (fmap headShown) . fst <$> asking (checkedAt created) (\gh -> headAtReport gh "acme/widget" Nothing beforePushes)
      mapM shownBy ["2026-01-01T12:00:00Z", "2026-01-01T12:00:01Z"] `shouldReturn` [Right (Just True), Right (Just False)]

    it "takes the last commit GitHub lists when its record of pushes or the branch's name cannot be read, and gives the name when it was read" $ do
      let headWithout path = fst <$> asking (\call -> if path == callPath call then (500, Null) else listing lastCommit call) (\gh -> headAtReport gh "acme/widget" Nothing posted)
      mapM headWithout ["/repos/acme/widget/activity?ref=refs%2Fheads%2Fmain&per_page=100", "/repos/acme/widget"]
        `shouldReturn` [Right (Just (BranchHead (whole "aaa") (DefaultBranch name) False False posted)) | name <- [Just "main", Nothing]]

    it "takes the head of the branch that the report links, also when only GitHub's list of its commits gives one" $ do
      let ofBranch call = case callPath call of
            "/repos/acme/widget/activity?ref=refs%2Fheads%2Fm4&per_page=100" -> (200, recorded pushes)
            "/repos/acme/widget/commits?sha=m4&until=2026-01-01T12:00:01Z&per_page=1" -> lastCommit
            _ -> (404, Null)
      mapM (fmap fst . asking ofBranch . (\reportAt gh -> headAtReport gh "acme/widget" (Just "m4") reportAt)) [posted, beforePushes]
        `shouldReturn` [Right (Just (BranchHead pushedSha (LinkedBranch "m4") True True posted)), Right (Just (BranchHead (whole "aaa") (LinkedBranch "m4") False False beforePushes))]

  describe "pushedHead" $ do
    it "takes the commit the last push before the report left on the branch, whatever a later push did" $
      fmap (pushedHead (at "2026-01-05T00:00:00Z")) (eitherDecode pushes) `shouldBe` Right (Just "bbb0123456789abcdef0123456789abcdef01234")

    it "takes the last push before the report also when the record gives the oldest first" $
      fmap (pushedHead (at "2026-01-05T00:00:00Z")) (eitherDecode "[{\"after\": \"aaa0123456789abcdef0123456789abcdef01234\", \"timestamp\": \"2026-01-02T00:00:00Z\"}, {\"after\": \"bbb0123456789abcdef0123456789abcdef01234\", \"timestamp\": \"2026-01-03T00:00:00Z\"}]")
        `shouldBe` Right (Just "bbb0123456789abcdef0123456789abcdef01234")

    it "takes none when GitHub's record of pushes does not reach back to the report" $
      fmap (pushedHead (at "2026-01-01T00:00:00Z")) (eitherDecode pushes) `shouldBe` Right Nothing

    it "takes a push made at the very time of the report, but none GitHub gives no time for" $ do
      fmap (pushedHead (at "2026-01-03T00:00:00Z")) (eitherDecode pushes) `shouldBe` Right (Just "bbb0123456789abcdef0123456789abcdef01234")
      fmap (pushedHead (at "2026-01-05T00:00:00Z")) (eitherDecode "[{\"after\": \"bbb0123456789abcdef0123456789abcdef01234\", \"timestamp\": null}]") `shouldBe` Right Nothing

  describe "branchAt" $
    it "gives what a branch held at a time, nothing where GitHub records no push or has no such branch, and the reason where its record starts later or was not read" $ do
      let held time = branchAt (at time) . uncurry readAnswer
      map (held "2026-01-05T00:00:00Z") [(200, pushes), (200, "[]"), (404, ""), (500, "")]
        `shouldBe` [Right (Just pushedSha), Right Nothing, Right Nothing, Left "GitHub answered 500"]
      held "2026-01-01T00:00:00Z" (200, pushes) `shouldBe` Left "GitHub's record of pushes does not reach back that far"

  describe "deliveredTarget" $ do
    it "delivers the commit of the release the report links, and passes on a check suite GitHub created for it before the report, without reading the pushes" $ do
      ((target, Just refCheck), paths) <- delivering (commitAt "2026-01-02T00:00:00Z") "2026-01-05T00:00:00Z"
      (targetSha target, targetBeforeReport target, checkStatus refCheck) `shouldBe` (suiteSha, True, Pass)
      paths `shouldBe` ["/repos/acme/widget/commits/v1.2.0", "/repos/acme/widget/commits/" <> suiteSha <> "/check-suites?per_page=100"]

    it "keeps the commit of each other version the report names beside the newest one, once, with the first words the report has for it, and none when it names no other" $ do
      let versions call
            | any (`T.isSuffixOf` callPath call) ["/commits/v1.1.0", "/commits/eee0123456789abcdef0123456789abcdef01234"] =
                (200, recorded "{\"sha\": \"eee0123456789abcdef0123456789abcdef01234\", \"commit\": {\"committer\": {\"date\": \"2026-01-01T00:00:00Z\"}}}")
            | otherwise = widget (commitAt "2026-01-02T00:00:00Z") call
          beside names = targetAlsoNamed . fst . fst <$> asking versions (\gh -> deliveredTarget Map.empty gh (at "2026-01-05T00:00:00Z") "acme/widget" (map ("https://github.com/acme/widget/" <>) names) "" [])
      beside ["releases/tag/v1.1.0", "releases/tag/v1.2.0", "commit/eee0123456789abcdef0123456789abcdef01234"]
        `shouldReturn` [NamedCommit{namedSha = "eee0123456789abcdef0123456789abcdef01234", namedHow = "release v1.1.0"}]
      beside ["releases/tag/v1.2.0"] `shouldReturn` []

    it "leaves the check unverified for a commit its committer dated before the report but GitHub first saw after it, by a check suite and a push, as when a tag is moved" $ do
      ((target, Just refCheck), _) <- delivering (commitAt "2026-01-01T00:00:00Z") "2026-01-02T12:00:00Z"
      (targetSha target, targetBeforeReport target, checkStatus refCheck) `shouldBe` (suiteSha, False, Unverified)

    it "passes on a push before the report when GitHub created no check suite for the commit" $ do
      let noSuite call
            | "/check-suites" `T.isInfixOf` callPath call = (200, recorded "{\"total_count\": 0, \"check_suites\": []}")
            | otherwise = widget (commitAt "2026-01-02T00:00:00Z") call
      ((target, Just refCheck), _) <- linking noSuite [] "2026-01-08T00:00:00Z"
      (targetSha target, targetBeforeReport target, checkStatus refCheck) `shouldBe` (suiteSha, True, Pass)

    it "gives GitHub's answer when the check suites or the pushes could not be read, unless the other of the two shows that the commit was there" $ do
      let answers (checkSuites, activity) call
            | "/check-suites" `T.isInfixOf` callPath call = checkSuites
            | "/activity" `T.isInfixOf` callPath call = activity
            | otherwise = widget (commitAt "2026-01-02T00:00:00Z") call
          said reportAt records = fmap outcome . snd . fst <$> linking (answers records) [] reportAt
          noSuites = (200, object ["check_suites" .= ([] :: [Value])])
          pushed = (200, recorded pushes)
          refused = (403, object ["message" .= ("API rate limit exceeded." :: Text)])
          notKnown why =
            ( Unverified
            , "release v1.2.0 of acme/widget is commit abc012345678, but the review could not read all of GitHub's records of it, so it is not known whether it was there by the report's last change: " <> why <> "."
            )
      mapM (said "2026-01-05T00:00:00Z") [((500, Null), pushed), (noSuites, refused), ((500, Null), refused)]
        `shouldReturn` map (Just . notKnown) ["GitHub answered 500", "GitHub answered 403: API rate limit exceeded", "GitHub answered 403: API rate limit exceeded"]
      fmap fst <$> said "2026-01-08T00:00:00Z" ((500, Null), pushed) `shouldReturn` Just Pass

    it "passes on the commit's full hash in the report, and asks GitHub for no check suite or push" $ do
      let said = ReportComment{reportId = 1, reportAuthor = "grantee-one", reportCreatedAt = at "2026-01-02T12:00:00Z", reportEditedAt = Nothing, reportUrl = "", reportBody = "Built from " <> suiteSha <> "."}
      ((target, Just refCheck), paths) <- linking (widget (commitAt "2026-01-02T00:00:00Z")) [said] "2026-01-02T12:00:00Z"
      (targetBeforeReport target, outcome refCheck)
        `shouldBe` (True, (Pass, "release v1.2.0 of acme/widget is commit " <> T.take 12 suiteSha <> ", and the report holds its full hash, so it was there by the report's last change."))
      paths `shouldBe` ["/repos/acme/widget/commits/v1.2.0"]

    it "guesses the head the last push before the report left when the release's commit is later or GitHub has no such tag, and guesses none when GitHub answers 500" $ do
      ((later, Just refCheck), _) <- delivering (commitAt "2026-01-06T00:00:00Z") "2026-01-05T00:00:00Z"
      ((missing, _), _) <- delivering (404, Null) "2026-01-05T00:00:00Z"
      ((failed, _), paths) <- delivering (500, Null) "2026-01-05T00:00:00Z"
      checkDetail refCheck `shouldBe` "The delivery report names release v1.2.0, but the commit there was made after the report. Checks use the head of the default branch main at the delivery report's last change on 2026-01-05, bbb012345678."
      map targetSha [later, missing, failed] `shouldBe` [pushedSha, pushedSha, ""]
      paths `shouldBe` ["/repos/acme/widget/commits/v1.2.0"]

    it "guesses the last commit GitHub lists up to the report where the record of pushes does not reach back that far, with the day of the report" $ do
      let listed call
            | callPath call == "/repos/acme/widget/commits?until=2026-01-01T12:00:01Z&per_page=1" =
                (200, recorded "[{\"sha\": \"aaa0123456789abcdef0123456789abcdef01234\", \"commit\": {\"committer\": {\"date\": \"2026-01-01T00:00:00Z\"}}}]")
            | otherwise = widget (404, Null) call
      ((target, _), _) <- linking listed [] "2026-01-01T12:00:00Z"
      (targetSha target, targetHow target, targetBeforeReport target)
        `shouldBe` ("aaa0123456789abcdef0123456789abcdef01234", "last commit of the default branch main dated before the delivery report's last change on 2026-01-01", False)

    it "names the newest release that GitHub lists beside a guessed commit, none when the list cannot be read, and asks for no list when the check fails" $ do
      let releasing answer call = if "/releases?" `T.isInfixOf` callPath call then answer else widget (404, Null) call
          listed = (200, recorded "[{\"tag_name\": \"v1.1.0\", \"published_at\": \"2026-01-04T00:00:00Z\"}]")
          noted answer report = do
            ((_, Just refCheck), paths) <- asking (releasing answer) (\gh -> deliveredTarget Map.empty gh posted "acme/widget" [] report [])
            pure (snd (T.breakOn " The newest" (checkDetail refCheck)), any ("/releases?" `T.isInfixOf`) paths)
      noted listed "It is at https://github.com/acme/widget." `shouldReturn` (" The newest release by then is v1.1.0, published on 2026-01-04.", True)
      noted (500, Null) "It is at https://github.com/acme/widget." `shouldReturn` ("", True)
      noted listed "Released v1.3.0 of https://github.com/acme/widget." `shouldReturn` ("", False)
      -- GitHub gives the releases, and no commit up to the report
      fmap outcome . snd . fst <$> asking (\call -> if "/releases?" `T.isInfixOf` callPath call then listed else (200, recorded "[]")) (\gh -> deliveredTarget Map.empty gh posted "acme/widget" [] "" [])
        `shouldReturn` Just (Unverified, "No commit of the repository before the delivery report could be read. The newest release by then is v1.1.0, published on 2026-01-04.")

    it "has no commit of a repository that GitHub does not show, asks for no releases of it, and has a check of it only when the report names it by its site alone" $ do
      let notShown url = asking (const (404, Null)) (\gh -> deliveredTarget Map.empty gh posted "acme/widget" [url] "" [])
      ((target, refCheck), paths) <- notShown "https://github.com/acme/widget"
      (targetSha target, refCheck) `shouldBe` ("", Nothing)
      paths `shouldSatisfy` (not . any (T.isInfixOf "/releases?"))
      ((_, ofSite), _) <- notShown "https://acme.github.io/widget/"
      fmap outcome ofSite `shouldBe` Just (Unverified, "No commit of the repository before the delivery report could be read.")

    it "delivers the commit of a version the report says is published, and fails nothing when the repository has no tag for it" $ do
      (target, _) <- stating "" (commitAt "2026-01-02T00:00:00Z")
      (guessed, Just refCheck) <- stating "" (404, Null)
      (targetSha target, targetHow target) `shouldBe` (suiteSha, "version 1.2.0 named in the delivery report")
      (targetSha guessed, checkStatus refCheck) `shouldBe` (pushedSha, Unverified)

    it "links the code it takes as delivered, or the repository when no commit of it could be read" $ do
      (_, cited) <- stating "" (commitAt "2026-01-02T00:00:00Z")
      (_, guessed) <- stating "" (404, Null)
      ((_, unknown), _) <- asking (const (200, recorded "[]")) (\gh -> deliveredTarget Map.empty gh posted "acme/widget" [] "" [])
      (_, failed) <- stating "" (500, Null)
      map (>>= checkUrl) [cited, guessed, unknown, failed]
        `shouldBe` map (Just . ("https://github.com/acme/widget" <>)) ["/tree/" <> suiteSha, "/tree/" <> pushedSha, "", ""]

    it "fails the check for a tag the report cites that the repository does not have, though a version the report says is published has a commit after the report" $ do
      (_, Just refCheck) <- stating "Released v1.3.0. " (commitAt "2026-01-06T00:00:00Z")
      outcome refCheck `shouldBe` (Fail, "The delivery report names tag v1.3.0, which acme/widget does not have.")

    it "fixes the code at a version of two numbers that the report only states, and leaves the check unverified when the repository has no tag for it" $ do
      let tagged call
            | callPath call == "/repos/acme/widget/commits/v1.2" = commitAt "2026-01-02T00:00:00Z"
            | otherwise = widget (404, Null) call
          delivered version = do
            ((target, Just refCheck), _) <- asking tagged (\gh -> deliveredTarget Map.empty gh (at "2026-01-05T00:00:00Z") "acme/widget" [] ("Release " <> version <> " of https://github.com/acme/widget is out.") [])
            pure (targetSha target, checkStatus refCheck)
      delivered "1.2" `shouldReturn` (suiteSha, Pass)
      delivered "1.3" `shouldReturn` (pushedSha, Unverified)

    it "takes the head at the report of the branch that the report links when it names no version, and says that a branch was taken" $ do
      let branches call = case callPath call of
            "/repos/acme/widget/git/matching-refs/heads/m4" -> (200, recorded "[{\"ref\": \"refs/heads/m4\"}]")
            "/repos/acme/widget/activity?ref=refs%2Fheads%2Fm4&per_page=100" -> (200, recorded pushes)
            _ -> (404, Null)
      ((target, Just refCheck), _) <- asking branches (\gh -> deliveredTarget Map.empty gh posted "acme/widget" ["https://github.com/acme/widget/tree/m4/examples"] "" [])
      (targetSha target, targetHow target, targetGuessed target)
        `shouldBe` (pushedSha, "head of the branch m4, which the report links, at the delivery report's last change on 2026-01-05", True)
      checkDetail refCheck
        `shouldBe` "The delivery report names no tag or commit that acme/widget had by the time of the report, so the delivered version is not known. Checks use the head of the branch m4, which the report links, at the delivery report's last change on 2026-01-05, bbb012345678."

  describe "guessedTarget" $ do
    it "takes a branch head as there by the report when a time of GitHub's own shows it, by a push or a check suite, and not when only the date its committer set does" $
      map ((\target -> (targetHow target, targetBeforeReport target)) . fst . guessedTarget Map.empty "acme/sdk" [] [] . Just) [BranchHead pushedSha (DefaultBranch (Just "main")) True True posted, BranchHead pushedSha (DefaultBranch Nothing) True True posted, BranchHead (whole "aaa") (DefaultBranch Nothing) False True posted, BranchHead (whole "aaa") (DefaultBranch (Just "main")) False False posted, BranchHead (whole "aaa") (LinkedBranch "m4") False False posted]
        `shouldBe` [("head of the default branch main at the delivery report's last change on 2026-01-05", True), ("head of the default branch at the delivery report's last change on 2026-01-05", True), ("last commit of the default branch dated before the delivery report's last change on 2026-01-05", True), ("last commit of the default branch main dated before the delivery report's last change on 2026-01-05", False), ("last commit of the branch m4, which the report links, dated before the delivery report's last change on 2026-01-05", False)]

    it "says in the check why the version is not fixed and which commit the checks use, with the day of the report" $
      checkDetail (snd (guessedTarget Map.empty "acme/sdk" [] [] (Just (BranchHead "aaa0123456789abcdef0123456789abcdef01234" (DefaultBranch (Just "main")) False False posted))))
        `shouldBe` "The delivery report names no tag or commit that acme/sdk had by the time of the report, so the delivered version is not known. Checks use the last commit of the default branch main dated before the delivery report's last change on 2026-01-05, aaa012345678."

    it "fails the check when the repository has none of the tags and commits the report cites, and still takes the branch head, but not when no commit of it could be read" $ do
      let cited = [CitedRef "v1.4.0" "tag v1.4.0"]
          (target, refCheck) = guessedTarget Map.empty "acme/sdk" cited [] (Just (BranchHead "bbb0123456789abcdef0123456789abcdef01234" (DefaultBranch (Just "main")) True True posted))
      (targetSha target, targetGuessed target) `shouldBe` ("bbb0123456789abcdef0123456789abcdef01234", True)
      (checkStatus refCheck, checkCode refCheck, checkDetail refCheck) `shouldBe` (Fail, Just Absent, "The delivery report names tag v1.4.0, which acme/sdk does not have.")
      checkStatus (snd (guessedTarget Map.empty "acme/sdk" cited [] Nothing)) `shouldBe` Unverified

    it "says in the check's code when the report cites no tag, release or commit, and not when it cites a release that the repository lacks" $ do
      let codeOf cited = checkCode (snd (guessedTarget Map.empty "acme/sdk" cited [] (Just (BranchHead pushedSha (DefaultBranch Nothing) True True posted))))
      map codeOf [[], [CitedRef "v1.4.0" "release v1.4.0"]] `shouldBe` [Just Unnamed, Nothing]

    it "leaves the check unverified when the repository has one of the tags the report cites, though from after the report" $ do
      let cited = [CitedRef "v1.4.0" "tag v1.4.0", CitedRef "v1.3.0" "tag v1.3.0"]
          after = pick "v1.4.0" "ccc" (at "2026-01-10T00:00:00Z")
          refCheck = snd (guessedTarget Map.empty "acme/sdk" cited [after] (Just (BranchHead "bbb0123456789abcdef0123456789abcdef01234" (DefaultBranch (Just "main")) True True posted)))
      outcome refCheck `shouldBe` (Unverified, "The delivery report names tag v1.4.0, but the commit there was made after the report. Checks use the head of the default branch main at the delivery report's last change on 2026-01-05, bbb012345678.")

    it "neither fails the check on a release link to a tag the repository lacks, which MS-EVIDENCE fails as a link that does not open, nor names it when the check fails on another citation" $ do
      let release = CitedRef "v1.4.0" "release v1.4.0"
          branchHead = Just (BranchHead "bbb0123456789abcdef0123456789abcdef01234" (DefaultBranch (Just "main")) True True posted)
      checkStatus (snd (guessedTarget Map.empty "acme/sdk" [release] [] branchHead)) `shouldBe` Unverified
      checkDetail (snd (guessedTarget Map.empty "acme/sdk" [release, CitedRef "v1.3.0" "tag v1.3.0"] [] branchHead))
        `shouldBe` "The delivery report names tag v1.3.0, which acme/sdk does not have."

  describe "nameRelease" $
    it "adds the newest release that was published by the report to the check's words, and nothing when there was none by then or none has a time" $ do
      let release tag time = Release{releaseTag = tag, releaseAt = Just (at time), releaseIsRelease = True}
          older = release "v1.0.0" "2026-01-02T00:00:00Z"
          newer = release "v1.1.0" "2026-01-04T00:00:00Z"
          later = release "v1.2.0" "2026-01-06T00:00:00Z"
          named releases = checkDetail (nameRelease posted releases (check Map.empty "MS-REF" Unverified "acme/sdk" "Checks use main."))
      map named [[], [later], [older{releaseAt = Nothing}], [older], [older, later, newer]]
        `shouldBe` ["Checks use main.", "Checks use main.", "Checks use main.", "Checks use main. The newest release by then is v1.0.0, published on 2026-01-02.", "Checks use main. The newest release by then is v1.1.0, published on 2026-01-04."]

  describe "pushShows" $ do
    it "takes the head the last push before the report left and a commit below it, but none pushed later, none of another branch, none GitHub cannot compare, and none for a report older than the pushes" $ do
      (gh, _) <- answering compared
      let shown day sha = pushShows gh "acme/widget" (whole sha) (at (day <> "T00:00:00Z"))
      mapM (shown "2026-01-05") ["bbb", "ddd", "ccc", "eee", "fff"] `shouldReturn` map Right [True, True, False, False, False]
      shown "2026-01-01" "ddd" `shouldReturn` Right False

    it "gives GitHub's answer when the branch's name, its record of pushes or its comparison of the two commits could not be read" $ do
      let failing part call = if part `T.isInfixOf` callPath call then (500, Null) else compared call
          shown answer = fst <$> asking answer (\gh -> pushShows gh "acme/widget" (whole "ddd") posted)
      forM_ [const (500, Null), failing "/activity", failing "/compare/"] $ \answer -> shown answer `shouldReturn` Left (GhStatus 500 "")

  describe "pushesTo" $ do
    it "gives the pushes to a branch, for HEAD those to the one that GitHub names as the default, and the error when it names none" $ do
      let pushed answer branch = asking answer (\gh -> fmap (pushedHead posted) <$> pushesTo gh "acme/widget" branch posted)
          record = "/repos/acme/widget/activity?ref=refs%2Fheads%2Fmain&per_page=100"
      pushed (widget (404, Null)) "main" `shouldReturn` (Right (Just pushedSha), [record])
      pushed (widget (404, Null)) "HEAD" `shouldReturn` (Right (Just pushedSha), ["/repos/acme/widget", record])
      pushed (const (404, Null)) "HEAD" `shouldReturn` (Left GhNotFound, ["/repos/acme/widget"])

    it "reads the record on, page by page, to the one with a push made by the time" $ do
      let newer = toJSON [object ["after" .= (whole "ccc" :: Text), "timestamp" .= at "2026-01-09T00:00:00Z"]]
          page call = if callPath call == "/older" then (recorded pushes, Just "/oldest") else (newer, Just "/older")
      (gh, calls) <- answeringPages page
      fmap (pushedHead posted) <$> pushesTo gh "acme/widget" "main" posted `shouldReturn` Right (Just pushedSha)
      map callPath . drop 1 <$> calls `shouldReturn` ["/older"]
  where
    cites repo reportLinks = citedRefs repo reportLinks . sectionsOf
    pick name sha when' =
      ResolvedRef (CitedRef name ("tag " <> name)) sha when'
    unread = [(CitedRef{citedRefName = "v1.4.0", citedRefHow = "tag v1.4.0"}, "GitHub answered 502: Bad Gateway")]
    -- GitHub's answers about acme/widget, also on the comparisons below
    compared call = maybe (widget (404, Null) call) (\status -> (200, object ["status" .= status])) (lookup (callPath call) comparisons)
    -- how the pushed bbb stands to a commit, in GitHub's word: the later ccc
    -- is above it, ddd is below it, and eee is on another branch
    comparisons =
      [ ("/repos/acme/widget/compare/" <> whole sha <> "..." <> whole "bbb" <> "?per_page=1&page=2", status)
      | (sha, status) <- [("ccc", "behind"), ("ddd", "ahead"), ("eee", "diverged" :: Text)]
      ]
    whole sha = sha <> "0123456789abcdef0123456789abcdef01234"
    suites =
      "{\"total_count\": 1, \"check_suites\": [{\"id\": 31962558744, \"head_branch\": \"main\", \"head_sha\": \"abc0123456789abcdef0123456789abcdef01234\", \"status\": \"completed\", \"conclusion\": \"success\", \"created_at\": \"2026-01-03T00:00:00Z\", \"updated_at\": \"2026-01-03T00:04:12Z\"}]}"
    pushes =
      "[{\"before\": \"bbb0123456789abcdef0123456789abcdef01234\", \"after\": \"abc0123456789abcdef0123456789abcdef01234\", \"ref\": \"refs/heads/main\", \"timestamp\": \"2026-01-07T00:00:00Z\", \"activity_type\": \"force_push\"}, {\"before\": \"aaa0123456789abcdef0123456789abcdef01234\", \"after\": \"bbb0123456789abcdef0123456789abcdef01234\", \"ref\": \"refs/heads/main\", \"timestamp\": \"2026-01-03T00:00:00Z\", \"activity_type\": \"push\"}, {\"before\": \"0000000000000000000000000000000000000000\", \"after\": \"aaa0123456789abcdef0123456789abcdef01234\", \"ref\": \"refs/heads/main\", \"timestamp\": \"2026-01-02T00:00:00Z\", \"activity_type\": \"branch_creation\"}]"
    suiteSha = "abc0123456789abcdef0123456789abcdef01234"
    pushedSha = "bbb0123456789abcdef0123456789abcdef01234"
    -- the time of the report a guessed commit is taken by
    posted = at "2026-01-05T00:00:00Z"
    -- the target and the check of acme/widget, and the paths GitHub was asked
    -- for, when a report of this time links release v1.2.0
    delivering tag = linking (widget tag) []
    -- the same when GitHub answers so and the report is these comments
    linking answer reports reportAt =
      asking answer $ \gh ->
        deliveredTarget Map.empty gh (at reportAt) "acme/widget" ["https://github.com/acme/widget/releases/tag/v1.2.0"] "" reports
    -- the target and the check of acme/widget when a report says, after these
    -- words, that the widget is published at 1.2.0
    stating before tag =
      fst <$> asking (widget tag) (\gh -> deliveredTarget Map.empty gh (at "2026-01-05T00:00:00Z") "acme/widget" [] (before <> "The widget, https://github.com/acme/widget, is published to npm (1.2.0).") [])
    -- GitHub's answers about acme/widget, with this one for tag v1.2.0
    widget tag call = case callPath call of
      "/repos/acme/widget/commits/v1.2.0" -> tag
      "/repos/acme/widget/commits/abc0123456789abcdef0123456789abcdef01234/check-suites?per_page=100" -> (200, recorded suites)
      "/repos/acme/widget" -> (200, recorded "{\"full_name\": \"acme/widget\", \"private\": false, \"default_branch\": \"main\"}")
      "/repos/acme/widget/activity?ref=refs%2Fheads%2Fmain&per_page=100" -> (200, recorded pushes)
      _ -> (404, Null)
    commitAt date =
      (200, recorded ("{\"sha\": \"abc0123456789abcdef0123456789abcdef01234\", \"node_id\": \"C_kwDOAAAAAA\", \"commit\": {\"message\": \"Release 1.2.0\", \"committer\": {\"date\": \"" <> date <> "\"}}}"))
