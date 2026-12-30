-- | What a reviewer can open in the report's lines, and what the code says
-- of the model's map: the statuses a map may name, the refusals when its
-- claims do not say what the status says, and the claims that the drop of
-- an ask may cite.
module Dfreview.Evidence.ArtifactsSpec (spec) where

import Control.Monad (forM_)
import Data.Either (isLeft, isRight)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config.Rules (check)
import Dfreview.Evidence.Artifacts
import Dfreview.Evidence.Checklist (ChecklistItem (..))
import Dfreview.Evidence.Checklist.Words (Signal (..))
import Dfreview.Evidence.TestAsk (docsEntry)
import Dfreview.StandIn (pullAddress)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..), findingId)
import Dfreview.Types.Claim (ClaimInput (..), SpecDoc (..), VerifiedClaim (..))
import Dfreview.Types.Evidence (MapStatus (..), Mapping (..))
import Dfreview.Types.Milestone
  ( Context (..)
  , IssueRef (..)
  , IssueState (..)
  , ReportComment (..)
  , Target (..)
  )
import Test.Hspec

-- | A delivery report of two comments, whose lines the claims cite.
theContext :: Context
theContext =
  Context
    { contextIssue = anIssue 42
    , contextSpec = error "the artifacts read no criterion"
    , contextDelivery = [aComment 0 10 (T.unlines reportLines), aComment 5 20 (T.unlines laterLines)]
    , contextLater = []
    , contextEarlier = []
    , contextOthers = []
    , contextTargets = [aTarget "acme/sdk"]
    }

anIssue :: Int -> Dfreview.Types.Milestone.IssueRef
anIssue number =
  IssueRef
    { issueRefNumber = number
    , issueRefTitle = "Milestone 1"
    , issueRefUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/42"
    , issueRefState = Open
    , issueRefBody = ""
    }

-- | The first comment's lines, which the report claims cite.
reportLines :: [Text]
reportLines =
  [ "Delivery of milestone 1."
  , "The SDK is released: https://github.com/acme/sdk/releases/tag/v1.0.0"
  , "Read the guide at `docs/guide.md`, and the crate `acme-core@1.2.3` is on crates.io."
  , "See acme/other#7 for the upstream change."
  , "The parties on the ledger are alice::1220abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456, and the update 1220abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789 was posted."
  , "The commit is `acme/sdk` | `abc1234`."
  , "The tests pass: `42 passed, 0 failed`."
  , "This line holds nothing a reviewer can open."
  , "The evidence went to the committee only."
  , "A7 was deferred to the next milestone."
  ]

-- | The second comment's lines.
laterLines :: [Text]
laterLines =
  [ "A later note."
  , "The demo is live at https://demo.acme.example/"
  ]

-- | One comment of the report, at an id and a time of its own.
aComment :: Int -> Int -> Text -> ReportComment
aComment ident day body =
  ReportComment
    { reportId = ident
    , reportAuthor = "acme-dev"
    , reportCreatedAt = read ("2026-01-" <> show (10 + day :: Int) <> " 10:00:00 UTC")
    , reportEditedAt = Nothing
    , reportUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/42#issuecomment-" <> T.pack (show ident)
    , reportBody = body
    }

-- | The delivered repository, at a commit the report names.
aTarget :: Text -> Target
aTarget repo =
  Target
    { targetRepo = repo
    , targetSha = "abc1234def5678"
    , targetHow = "tag v1.0.0 named in the report"
    , targetGuessed = False
    , targetBeforeReport = True
    , targetAlsoNamed = []
    }

-- | The lines of comment 0, from 1 to 10.
comment0 :: Int -> Int -> ClaimInput
comment0 = ReportText 0

spec :: Spec
spec = describe "Dfreview.Evidence.Artifacts" $ do
  describe "stateOf" $ do
    it "cannot open a link to another milestone's issue of the Fund" $
      fst (stateOf theContext [] Artifact{artifactKind = KindUrl, artifactRef = "https://github.com/canton-foundation/canton-dev-fund/issues/7"})
        `shouldBe` ArtifactUnreachable

    it "reads a link to the milestone's own issue like any other" $
      fst (stateOf theContext [] Artifact{artifactKind = KindUrl, artifactRef = "https://github.com/canton-foundation/canton-dev-fund/issues/42"})
        `shouldBe` ArtifactOk

    it "calls a link dead where a check found it gone, and not where it may open all the same" $ do
      let linkState url = fst (stateOf theContext{contextTargets = map aTarget ["acme/sdk", "acme/cli"]} [goneLink url] (Artifact KindUrl url))
      filter ((/= ArtifactDead) . linkState) ["https://acme.example/guide", "https://www.npmjs.com/package/@acme/sdk", "https://github.com/acme/api/commit/abc1234", "https://github.com/acme/sdk/releases/tag/v2", "https://github.com/acme/sdk/commit/abc1234", "https://github.com/acme/sdk/releases/tag/v1.0.0", "https://github.com/acme/other/blob/main/docs/new.md", "https://github.com/acme/other/tree/main/docs"]
        `shouldBe` []
      filter ((/= ArtifactUnreachable) . linkState) ["https://github.com/acme/sdk/blob/main/docs/new.md", "https://github.com/Acme/SDK/blob/main/docs/new.md", "https://github.com/acme/sdk/tree/main/docs", "https://raw.githubusercontent.com/acme/sdk/main/README.md", "https://acme.example", "https://acme.example/#install"]
        `shouldBe` []
      filter ((/= ArtifactOk) . linkState) ["https://api.acme.example/health", "https://acme.example/api", "https://acme.example/api/status", "https://acme.example/v1", "https://acme.example/v1?page=2", "https://acme.example/v1#auth"]
        `shouldBe` []

    it "reads what a check found of the same link, with a trailing slash or without, and nothing of another link" $ do
      let guideState found = fst (stateOf theContext [found] (Artifact KindUrl "https://acme.example/guide"))
          walled url = (check mempty "MS-EVIDENCE" Unverified url "the page asks for a sign-in"){checkCode = Just SignIn}
      map guideState [goneLink "https://acme.example/guide/", walled "https://acme.example/guide/"] `shouldBe` [ArtifactDead, ArtifactUnreachable]
      map guideState [goneLink "https://acme.example/other", walled "https://acme.example/other"] `shouldBe` [ArtifactOk, ArtifactOk]

    it "calls a path dead only where a failed files check names it whole, a folder and a path that starts with ./ too" $ do
      let missing = (check mempty "MS-FILES" Fail "3 paths" "The delivery report names docs, src/lib.rs and ci/test.yml, which are not in acme/sdk at abc1234def56."){checkCode = Just Absent}
          pathState found path = fst (stateOf theContext [found] (Artifact KindPath path))
      filter ((/= ArtifactDead) . pathState missing) ["docs/", "./src/lib.rs", "ci/test.yml"] `shouldBe` []
      filter ((/= ArtifactOk) . pathState missing) ["src/", "lib.rs", ".ci/test.yml", "report/", "../src/"] `shouldBe` []
      pathState missing{checkStatus = Unverified, checkCode = Nothing} "src/lib.rs" `shouldBe` ArtifactOk

    it "cannot open an update ID that the check of them names, unverified or rejected, and can open any other" $ do
      let named status = check mempty "MS-ONCHAIN" status "Update IDs" "The configured Scan does not have 1 of the 2 update IDs that the delivery report cites: 1220abababab."
          updateState status = fst . stateOf theContext [named status] . Artifact KindUpdate
      map (`updateState` ("1220" <> T.replicate 32 "ab")) [Unverified, Fail] `shouldBe` [ArtifactUnreachable, ArtifactUnreachable]
      updateState Unverified ("1220" <> T.replicate 32 "cd") `shouldBe` ArtifactOk

  describe "cannotOpen" $
    it "says so of a link that may be private or asks for a sign-in and of a rejected update, and not of a link that is gone or opens, an update that was not read or a missing file" $ do
      let found rule status code = (check mempty rule status "https://acme.example/guide" ""){checkCode = code}
      map cannotOpen [found "MS-EVIDENCE" Unverified (Just MaybePrivate), found "MS-EVIDENCE" Unverified (Just SignIn), found "MS-ONCHAIN" Fail Nothing]
        `shouldBe` [True, True, True]
      map cannotOpen [found "MS-EVIDENCE" Fail (Just Absent), found "MS-EVIDENCE" Pass Nothing, found "MS-ONCHAIN" Unverified Nothing, found "MS-FILES" Fail (Just Absent)]
        `shouldBe` [False, False, False, False]

  describe "checksAmendment" $
    it "is true for the link check of a pull request of the Fund, and not for that of a comment on one or of another repository's pull request, nor for the check of an attestation" $
      [checksAmendment (check mempty rule Pass url "It opens.") | (rule, url) <- [("MS-EVIDENCE", pullAddress 31), ("MS-EVIDENCE", pullAddress 31 <> "#issuecomment-5"), ("MS-EVIDENCE", "https://github.com/acme/sdk/pull/31"), ("AT-ATTEST", pullAddress 31)]]
        `shouldBe` [True, False, False, False]

  describe "artifactsIn" $ do
    it "finds a link" $
      artifactsIn (line 2) `shouldBe` [Artifact KindUrl "https://github.com/acme/sdk/releases/tag/v1.0.0"]

    it "finds a link once, without the mark that ends it, in a code span and in a table too" $ do
      let findsGuide = (== [Artifact KindUrl "https://acme.example/guide"]) . artifactsIn
      filter (not . findsGuide) ["The guide is at https://acme.example/guide" <> mark | mark <- [".", ",", ":", ";", "!", "?", "**", "_", "~~"]]
        `shouldBe` []
      filter (not . findsGuide) ["Open `https://acme.example/guide` first.", "|Part|Evidence|\n|-|-|\n|Guide|https://acme.example/guide|"]
        `shouldBe` []

    it "finds a backticked path and a package version on the same line" $
      artifactsIn (line 3)
        `shouldMatchList` [Artifact KindPath "docs/guide.md", Artifact KindPackage "acme-core@1.2.3"]

    it "leaves a path that only labels a link to it to that link, and finds one that stands on another line too or labels a link to another place" $ do
      let link place = "[`docs/new.md`](https://github.com/acme/other/" <> place <> ")"
          linked place = Artifact KindUrl ("https://github.com/acme/other/" <> place)
          file = "blob/main/docs/new.md"
      map artifactsIn [link file, link file <> "\n\nWe wrote `docs/new.md`.", link "releases"]
        `shouldBe` [[linked file], [linked file, Artifact KindPath "docs/new.md"], [linked "releases", Artifact KindPath "docs/new.md"]]

    it "finds a path with its whole extension" $
      artifactsIn "The manifest is `package.json`, and the page is `src/App.tsx`."
        `shouldBe` [Artifact KindPath "package.json", Artifact KindPath "src/App.tsx"]

    it "finds a path with any ending the files check reads, a file known by its name and a folder, also with no last slash, but no repository, address, package version, media type or name of a method" $ do
      let paths name = map artifactRef (artifactsIn ("It is in `" <> name <> "`."))
          files = ["src/Main.hs", "guide.rst", "docs/index.adoc", "notes.TXT", "flake.nix", "LICENSE", "LICENSE-MIT", "Makefile", "docker/Dockerfile.dashboard", "docs/", "examples/ledger_app", "./pkg/crypto/x509"]
      map paths files `shouldBe` map pure files
      map paths ["acme/sdk", "github.com/acme/sdk/blob/main/README.md", "packages/cli@next", "application/json", "tools/list", "license", "examples", "_test.go"] `shouldBe` replicate 8 []

    it "finds a short pull request reference" $
      artifactsIn (line 4) `shouldBe` [Artifact KindPull "acme/other#7"]

    it "finds a party ID and an update ID, and no update in the party's fingerprint" $
      artifactsIn (line 5)
        `shouldContain` [Artifact KindUpdate "1220abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789"]

    it "finds a pinned commit" $
      artifactsIn (line 6) `shouldContain` [Artifact KindPin "abc1234"]

    it "finds a pasted test log" $
      artifactsIn (line 7) `shouldBe` [Artifact KindLog "test output"]

    it "finds nothing in a plain sentence" $
      artifactsIn (line 8) `shouldBe` []

    it "takes a library named as a script for no file" $
      artifactsIn "It runs on `Node.js`, as `src/App.js` shows." `shouldBe` [Artifact KindPath "src/App.js"]

    it "finds no Fund pull request, which is the proposal, and no link of its own" $
      artifactsIn "The proposal is at https://github.com/canton-foundation/canton-dev-fund/pull/7."
        `shouldBe` []

    it "reads a bare number as an issue of the Fund, and not one inside an address, whatever the case of its scheme" $ do
      artifactsIn "The flow is described in #12." `shouldBe` [issue12]
      artifactsIn "The flow: HTTPS://acme.io/flow?#12" `shouldNotContain` [issue12]

    it "takes no number after a word such as milestone for an issue, on any line, late in one, in brackets or beside emphasis" $ do
      filter (not . null . artifactsIn) ["Delivery report.\nThis closes milestone #12.", "We delivered everything promised for milestone #12 of the grant.", "This closes milestone (#12).", "**Milestone** #12 is delivered.", "_Milestone_ #12 is delivered.", "_Milestone #12 is delivered._"]
        `shouldBe` []
      filter ((/= [issue12]) . artifactsIn) ["We closed the last phase\n- #12 is the follow-up.", "Milestone #12 is done, and the follow-up is #12.", "Shared with our counterparts #12.", "The fix for next_steps #12 is in."]
        `shouldBe` []

    it "takes no number in code for an issue, which GitHub does not link there" $ do
      filter (not . null . artifactsIn) ["Run `gh issue view #12` to see the log.", "The log:\n\n```\n$ gh issue view #12\n```", "- The log:\n\n  ```\n  $ gh issue view #12\n  The issue is open.\n  ```", "The log:\n\n    $ gh issue view #12"]
        `shouldBe` []
      filter ((/= [issue12]) . artifactsIn) ["Run `make test`, as #12 asks.", "As #12 asks:\n\n```\n$ gh issue view #7\n```", "```\n$ gh issue view #7\n```\n\nThe follow-up is #12."]
        `shouldBe` []

  describe "showsTestLog" $ do
    it "takes a runner's count for a test log only in code, and cargo's summary line wherever it stands" $ do
      let logs = ["The tests pass with `42 passed, 0 failed`.", "The run:\n\n```\n42 passed, 0 failed\n```", "test result: ok. 12 passed; 0 failed"]
      filter showsTestLog ("All 42 tests pass." : logs) `shouldBe` logs

    it "takes the output of go test, Gradle and node:test in a code block or a code span, but none outside code, nor code that holds a command, only failed tests or only a test that printed that it skipped its work" $ do
      let inBlock code = "```\n" <> code <> "\n```"
          nodeLog = "# tests 3\n# pass 3\n# fail 0"
          skipLog = "=== RUN   TestNode\n    node_test.go:12: skipping: no ledger is reachable\n--- PASS: TestNode (0.00s)"
          logs = "It ends in `ok  github.com/acme/sdk  0.012s`." : map inBlock ["ok  \tgithub.com/acme/sdk\t0.012s", "LedgerTest > submits() PASSED", nodeLog]
          others = nodeLog : map inBlock ["go test ./...", "LedgerTest > submits() FAILED", skipLog]
      filter showsTestLog (logs <> others) `shouldBe` logs

  describe "citedLines" $
    it "gives the lines a claim cites, and with a line in a code block the fences of that block and of no other" $ do
      let pasted = ["The run:", "```", "$ npm test", "~~~", "42 passed, 0 failed", "```", "The lint:", "```", "$ npm run lint", "```"]
          cited from to = T.lines (citedLines theContext{contextDelivery = [aComment 0 10 (T.unlines pasted)]} (comment0 from to))
      cited 1 1 `shouldBe` ["The run:"]
      cited 5 5 `shouldBe` ["```", "42 passed, 0 failed", "```"]
      cited 1 2 `shouldBe` ["The run:", "```", "```"]
      cited 6 7 `shouldBe` ["```", "```", "The lint:"]
      cited 5 9 `shouldBe` ["```", "42 passed, 0 failed", "```", "The lint:", "```", "$ npm run lint", "```"]

  describe "judgeMapping" $ do
    it "accepts none with no claims" $
      judgeMapping theContext [] Map.empty (Mapping "A1" MapNone []) `shouldBe` Right ()

    it "refuses none with claims" $ do
      let accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 8 8))
      judgeMapping theContext [] accepted (Mapping "A1" MapNone ["abc123"])
        `shouldSatisfy` refusedWith "none cites no claims"

    it "accepts a statement whose lines hold nothing to open" $ do
      let accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 8 8))
      judgeMapping theContext [] accepted (Mapping "A1" MapStatement ["abc123"]) `shouldBe` Right ()

    it "refuses a statement whose lines, or a line between two of them in one comment, hold a link" $ do
      let cited = [("first", comment0 1 1), ("linked", comment0 2 2), ("last", comment0 8 8), ("later", ReportText 5 1 1)]
          accepted = Map.fromList [(ident, aClaim ident input) | (ident, input) <- cited]
          statement = judgeMapping theContext [] accepted . Mapping "A1" MapStatement
      forM_ [["linked"], ["first", "last"], ["last", "first"]] $ \claims ->
        statement claims `shouldSatisfy` refusedWith "the cited lines, or a line between them, hold something"
      statement ["first", "later"] `shouldBe` Right ()

    it "refuses a statement whose lines say the evidence is private" $ do
      let accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 9 9))
      judgeMapping theContext [] accepted (Mapping "A1" MapStatement ["abc123"])
        `shouldSatisfy` refusedWith "went to the committee only"

    it "accepts not_delivered whose lines say it was deferred" $ do
      let accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 10 10))
      judgeMapping theContext [] accepted (Mapping "A1" MapNotDelivered ["abc123"]) `shouldBe` Right ()

    it "refuses not_delivered whose lines say nothing of a deferral" $ do
      let accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 8 8))
      judgeMapping theContext [] accepted (Mapping "A1" MapNotDelivered ["abc123"])
        `shouldSatisfy` refusedWith "deferred, changed or not delivered"

    it "accepts private whose lines say the evidence went to the committee" $ do
      let accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 9 9))
      judgeMapping theContext [] accepted (Mapping "A1" MapPrivate ["abc123"]) `shouldBe` Right ()

    it "takes lines that offer the evidence on request for private, and refuses them for a statement" $ do
      let offered = theContext{contextDelivery = [aComment 0 10 "The signed letter is available on request."]}
          judged status = judgeMapping offered [] (Map.singleton "abc123" (aClaim "abc123" (comment0 1 1))) (Mapping "A1" status ["abc123"])
      judged MapPrivate `shouldBe` Right ()
      judged MapStatement `shouldSatisfy` refusedWith "set private if they say so of all that the item asks for"

    it "accepts evidence whose lines hold a link" $ do
      let accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 2 2))
      judgeMapping theContext [] accepted (Mapping "A1" MapEvidence ["abc123"]) `shouldBe` Right ()

    it "refuses evidence whose lines hold nothing a reviewer can open" $ do
      let accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 8 8))
      judgeMapping theContext [] accepted (Mapping "A1" MapEvidence ["abc123"])
        `shouldSatisfy` refusedWith "hold nothing a reviewer can open"

    it "refuses evidence whose only link an HTML comment hides from a reader" $ do
      let commented = theContext{contextDelivery = [aComment 0 10 "The SDK is released. <!-- https://github.com/acme/sdk/releases/tag/v1.0.0 -->"]}
          accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 1 1))
      judgeMapping commented [] accepted (Mapping "A1" MapEvidence ["abc123"])
        `shouldSatisfy` refusedWith "hold nothing a reviewer can open"

    it "accepts evidence whose line stands inside a pasted test log" $ do
      let pasted = theContext{contextDelivery = [aComment 0 10 "The run:\n\n```\n$ npm test\n42 passed, 0 failed\n```"]}
          accepted = Map.singleton "abc123" (aClaim "abc123" (comment0 5 5))
      judgeMapping pasted [] accepted (Mapping "A1" MapEvidence ["abc123"]) `shouldBe` Right ()

    it "reads a nested list item that a claim cites alone as prose, and a line of an indented code block as code" $ do
      let evidenceAt n body = judgeMapping theContext{contextDelivery = [aComment 0 10 body]} [] (Map.singleton "abc123" (aClaim "abc123" (comment0 n n))) (Mapping "A1" MapEvidence ["abc123"])
          nested = "- Done:\n    - On LocalNet, 42 passed.\n    - The fix is #12."
      evidenceAt 2 nested `shouldSatisfy` refusedWith "hold nothing a reviewer can open"
      evidenceAt 3 nested `shouldBe` Right ()
      evidenceAt 3 "The run:\n\n    42 passed" `shouldBe` Right ()

    it "accepts as evidence a quote on a page, also on one that is itself what the item asks for" $
      forM_ [UrlText, DeliveredPage] $ \quoted -> do
        let accepted = Map.singleton "abc123" (aClaim "abc123" (quoted "https://acme.example/docs" "The guide."))
        judgeMapping theContext [] accepted (Mapping "A1" MapEvidence ["abc123"]) `shouldBe` Right ()

    it "refuses a claim the code did not accept" $ do
      judgeMapping theContext [] Map.empty (Mapping "A1" MapEvidence ["zzz999"])
        `shouldSatisfy` refusedWith "not accepted claims"

    it "refuses evidence that cites a claim of a kind the pass does not use, also one on another account's comment" $
      forM_ [TextAtRef "acme/sdk" "src/Main.hs" 1 5, CommentText 3 1 1] $ \input -> do
        let accepted = Map.singleton "abc123" (aClaim "abc123" input)
        judgeMapping theContext [] accepted (Mapping "A1" MapEvidence ["abc123"])
          `shouldSatisfy` refusedWith "claims are not used here"

    it "takes a code check for a private source where a page asks for a sign-in, and for evidence only where it shows a delivered thing" $ do
      let page status = check mempty "MS-EVIDENCE" status "https://app.acme.example"
          walled = (page Unverified "The page asks for a sign-in."){checkCode = Just SignIn}
          opened = page Pass "The page answers."
          absent = (check mempty "MS-FILES" Fail "acme/sdk" "docs/guide.md is not there."){checkCode = Just Absent}
          rejected = check mempty "MS-ONCHAIN" Fail "1220ab" "The network rejected the update."
          run = check mempty "MS-CI" Pass "acme/sdk" "The run passed."
          amendment = check mempty "MS-EVIDENCE" Pass (pullAddress 31) "the pull request is merged"
          cited = [walled, opened, absent, rejected, run, amendment]
          taken status c = isRight (judgeMapping theContext [c] (Map.singleton (findingId c) (aClaim (findingId c) (CodeCheck (findingId c)))) (Mapping "A1" status [findingId c]))
      map (taken MapPrivate) cited `shouldBe` [True, False, False, False, False, False]
      map (taken MapEvidence) cited `shouldBe` [False, True, False, False, False, False]

    it "refuses a code check that this review does not have" $
      forM_ [MapPrivate, MapEvidence] $ \status ->
        judgeMapping theContext [] (Map.singleton "abc123" (aClaim "abc123" (CodeCheck "abc123"))) (Mapping "A1" status ["abc123"])
          `shouldSatisfy` isLeft

  describe "offersOnRequest" $
    it "finds what is available, given, disclosed, granted, provided, shared, sent or supplied on request, or available on demand, with up to eight words between, and not what runs or is built, loaded or sent on demand, nor what an API answers on request" $ do
      let offers = ["The signed letter is available on request.", "The findings are available to the Fund's security sub-committee on demand.", "Access to the team\8217s sheet is granted upon request.", "We provide the report on request.", "The report can be provided on request.", "We share the contracts on request.", "The contracts can be shared\nwith the committee on request.", "We send the letter on request.", "The letter is sent to Tech & Ops on request.", "The letter can be given to the committee, on request.", "The report is supplied **on request**.", "The findings are disclosed to a reviewer (on request)."]
          others = ["The suite runs daily and on demand.", "The provided image is built on demand.", "We provide a CLI that loads the contracts on demand.", "The faucet can send test tokens on demand.", "We share an API that answers on request.", "The report is available. The index is built on demand.", "The report is available to every reader of the site whose index is built on demand."]
      filter offersOnRequest (offers <> others) `shouldBe` offers

  describe "judgeDrop" $
    it "takes accepted claims on the report, a page, a code check or the milestone's own words, those on a file's lines only for the item whose ask quotes a README, and at least one" $ do
      let accepted = Map.fromList [(ident, aClaim ident input) | (ident, input) <- [("aaa111", comment0 1 1), ("bbb222", SpecText ProposalText 4 5), ("ccc333", TextAtRef "acme/sdk" "README.md" 301 301), ("ddd444", UrlText "https://acme.example/docs" "The guide."), ("eee555", CodeCheck "f0f0f0"), ("fff666", FileAtRef "acme/sdk" "LICENSE" True)]]
      judgeDrop docsEntry accepted ["aaa111", "bbb222", "ddd444", "eee555"] `shouldBe` Right ()
      judgeDrop docsEntry{itemPresentIf = [SignalDocsMatch]} accepted ["aaa111", "ccc333"] `shouldBe` Right ()
      judgeDrop docsEntry accepted ["ccc333"] `shouldSatisfy` refusedWith "TEXT_AT_REF claims are not used here"
      judgeDrop docsEntry accepted [] `shouldSatisfy` refusedWith "at least one accepted claim"
      judgeDrop docsEntry accepted ["zzz999"] `shouldSatisfy` refusedWith "not accepted claims: zzz999"
      judgeDrop docsEntry accepted ["aaa111", "fff666"] `shouldSatisfy` refusedWith "FILE_AT_REF claims are not used here"

-- | One line of the first comment, by its number.
line :: Int -> Text
line n = T.lines (reportCommentBody 0) !! (n - 1)

-- | The body of one comment of the context.
reportCommentBody :: Int -> Text
reportCommentBody ident =
  T.concat [reportBody comment | comment <- contextDelivery theContext, reportId comment == ident]

-- | A check that found nothing at a link of the report.
goneLink :: Text -> Check
goneLink url = (check mempty "MS-EVIDENCE" Fail url "The delivery report cites it, but the page is gone."){checkCode = Just Absent}

-- | The link that a bare #12 names.
issue12 :: Artifact
issue12 = Artifact KindUrl "https://github.com/canton-foundation/canton-dev-fund/issues/12"

-- | One claim code accepted, with its id and input.
aClaim :: Text -> ClaimInput -> VerifiedClaim
aClaim ident input =
  VerifiedClaim
    { claimId = ident
    , claimInput = input
    , claimTrust = minBound
    , claimStanding = minBound
    , claimSummary = ""
    , claimQuote = Nothing
    , claimSources = []
    }

-- | Whether the answer is a refusal that says these words.
refusedWith :: Text -> Either Text () -> Bool
refusedWith said = \case
  Left why -> said `T.isInfixOf` why
  Right () -> False
