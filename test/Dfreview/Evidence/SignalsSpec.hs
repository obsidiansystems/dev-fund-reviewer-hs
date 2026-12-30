-- | Single signals and conditions of the evidence checklist, on small
-- facts. These cover defects found in review: a condition whose
-- pattern could never match, a signal with a check that read nothing,
-- two signals that threw away every match, versions and build steps
-- given in forms or places the signals did not read, and a link to a
-- branch read as missing evidence.
module Dfreview.Evidence.SignalsSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Config.Rules (check)
import Dfreview.Evidence.Checklist.Words (Condition (..), Kind (..), Signal (..))
import Dfreview.Evidence.Signals (Answer (..), Facts (..), condition, factsOf, signal)
import Dfreview.Evidence.Signals.Conditions (namesPublishedVersion, onlyOnSharedNetworks)
import Dfreview.Evidence.Signals.Facts (criteriaMarkdown, recordingsIn, withoutMarks)
import Dfreview.Spec.Draft (draft, numbered)
import Dfreview.StandIn (pullAddress)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Milestone
  ( Context (..)
  , CriterionKind (..)
  , IssueRef (..)
  , IssueState (..)
  , ReportComment (..)
  , SpecSource (..)
  , Target (..)
  )
import Dfreview.Types.Milestone qualified as M
import Dfreview.Types.TestMilestone (openProposal)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Evidence.Signals" $ do
  describe "criteriaMarkdown" $
    it "gives the Markdown of each criterion, where code keeps its backticks and a link its address, and nothing for a criterion that an older build wrote without it" $ do
      let written = ["The CLI prints `balance`.", "The SDK is at [acme/sdk](https://github.com/acme/sdk)."]
          review = reviewOf written "" []
          older = review{contextSpec = (contextSpec review){M.specCriteria = [criterion{M.criterionRaw = Nothing} | criterion <- M.specCriteria (contextSpec review)]}}
      [criteriaMarkdown (factsOf given []) | given <- [review, older]] `shouldBe` [written, []]

  describe "withoutMarks" $
    it "takes off the marks of bold and of code alone, so that a number reads as one without them and a link keeps its address" $
      map withoutMarks ["Rust **1.88**", "It settled `1.2 million` transactions.", "[1,200 users](https://acme.io/active_users)"]
        `shouldBe` ["Rust 1.88", "It settled 1.2 million transactions.", "[1,200 users](https://acme.io/active_users)"]

  describe "recordingsIn" $
    it "names a recording, a screenshot in Markdown or in HTML, or both, and nothing for a picture that code shows" $
      map recordingsIn ["https://youtu.be/abc", "![The flow](https://acme.io/flow.png)", "<img src=\"https://acme.io/flow.png\"> of https://youtu.be/abc", "`![The flow](https://acme.io/flow.png)`"]
        `shouldBe` [["a recording"], ["a screenshot"], ["a recording", "a screenshot"], []]

  describe "the condition that a criterion names what a program prints" $ do
    it "holds when a criterion names an output field" $
      condition CondCriteriaNameOutputs (factsOf (reviewOf ["The CLI prints the `balance` and `owner` fields."] "" []) [])
        `shouldBe` True

    it "holds when a criterion names the fields in code, which its text shows without backticks, in words with a link between them, or before the word for printing" $
      filter (not . namesOutputs) ["The CLI prints `balance` and `owner`.", "The CLI prints the [balance](https://acme.io/balance) and owner fields.", "The columns of the report are balance and owner."]
        `shouldBe` []

    it "does not hold for a criterion about something else" $
      condition CondCriteriaNameOutputs (factsOf (reviewOf ["Deliver a Daml library with tests."] "" []) []) `shouldBe` False

    it "does not hold for a name in code, or the word fields, in another list item than the word for printing" $
      filter namesOutputs ["`<PartyAvatar />`: a party's identity display; `<NetworkSwitcher />`: a dialog to select the network", "A form with five fields; weekly reports on the pilot"]
        `shouldBe` []

  describe "the condition that the delivery has a version to name" $
    it "holds for a delivered repository, a kind of work that is code or a package the report links, and not for a report with none of them" $ do
      let hasVersion body targets kinds = condition CondVersionedDelivery (factsOf (reviewOf [] body targets) []){factsKinds = Set.fromList kinds}
      hasVersion "The SDK is delivered." [guessed] [] `shouldBe` True
      filter (not . hasVersion "The SDK is delivered." [] . pure) [Code, Deployed, Integration] `shouldBe` []
      hasVersion "The SDK is at https://crates.io/crates/acme-core." [] [] `shouldBe` True
      hasVersion "The workshop took place." [] [Docs] `shouldBe` False

  describe "the signal that each delivered repository has a fixed version" $ do
    it "misses a repository whose commit was guessed" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "names every repository whose commit was guessed in one sentence" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk and acme/cli had by the time of the report."

    it "gives the words of the failed MS-REF check of a repository that does not have the tag the report cites, also one linked at a branch" $ do
      let absentTag = check mempty "MS-REF" Fail "acme/cli" "The delivery report names tag v1.0.0, which acme/cli does not have."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]) [absentTag])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report. The delivery report names tag v1.0.0, which acme/cli does not have."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/cli/tree/main" [guessed{targetRepo = "acme/cli"}]) [absentTag])
        `shouldBe` No "The delivery report names tag v1.0.0, which acme/cli does not have."

    it "gives the words of a failed MS-REF check alone when no other repository was guessed, and never those of a check that did not fail" $ do
      let answer status = signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]) [check mempty "MS-REF" status "acme/sdk" "The delivery report names tag v1.0.0, which acme/sdk does not have."])
      answer Fail `shouldBe` No "The delivery report names tag v1.0.0, which acme/sdk does not have."
      answer Unverified `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "leaves out the failed MS-REF check of a repository a later comment gives a version for" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]){contextLater = [commentOf 2 "acme/sdk is delivered as v1.2.0."]} [check mempty "MS-REF" Fail "acme/sdk" "The delivery report names tag v1.0.0, which acme/sdk does not have."])
        `shouldBe` No "The report names no tag or full commit that acme/cli had by the time of the report."

    it "credits a full commit hash in the same paragraph as the repository" $
      signal SignalNamedVersion (factsOf (reviewOf [] "acme/sdk is delivered at 0123456789abcdef0123456789abcdef01234567." [guessed]) [])
        `shouldSatisfy` isYes

    it "neither credits nor misses a repository linked at a branch, which is no fixed version" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/blob/main/src/Lib.daml" [guessed]) [])
        `shouldBe` branchOrTag

    it "names each guessed repository that is linked at a branch, and no other" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/main, https://github.com/acme/web/tree/main and https://github.com/acme/cli/tree/m3" [guessed, guessed{targetRepo = "acme/web", targetGuessed = False}, guessed{targetRepo = "acme/cli"}]) [])
        `shouldBe` Unclear "The report links acme/sdk and acme/cli at what may be a branch, and a branch can change."

    it "cannot tell when the review read no delivered repository" $
      signal SignalNamedVersion (factsOf (reviewOf [] "The SDK is delivered." []) [])
        `shouldBe` Unclear "The review read no delivered repository."

    it "credits a repository whose version is fixed, even when the report also links it at a branch" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/main" [guessed{targetGuessed = False}]) [])
        `shouldBe` Yes "acme/sdk at the delivered versions"

    it "misses a guessed repository linked at a tag or a full commit, which is no branch" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/v1.2.0" [guessed]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/blob/0123456789abcdef0123456789abcdef01234567/src/Lib.daml" [guessed]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "neither credits nor misses a guessed repository linked at a version of two numbers, which may be a branch" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/v1.2" [guessed]) [])
        `shouldBe` branchOrTag

    it "misses only the repositories that are not linked at a branch" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/main and https://github.com/acme/cli" [guessed, guessed{targetRepo = "acme/cli"}]) [])
        `shouldBe` No "The report names no tag or full commit that acme/cli had by the time of the report."

    it "misses a guessed repository linked at a commit hash as short as seven hex digits, but not at six" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/abc1234" [guessed]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/abc123" [guessed]) [])
        `shouldBe` branchOrTag

    it "neither credits nor misses a repository linked at a branch whose name has a slash, or at a tag not named like a version, such as m3" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/feature/cli" [guessed]) [])
        `shouldBe` branchOrTag
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/m3" [guessed]) [])
        `shouldBe` branchOrTag

    it "neither credits nor misses a repository whose raw file, blame, commit or commits are linked at a branch" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/raw/main/acme.dar" [guessed]) [])
        `shouldBe` branchOrTag
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/blame/main/src/Lib.daml" [guessed]) [])
        `shouldBe` branchOrTag
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/commit/main" [guessed]) [])
        `shouldBe` branchOrTag
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/commits/main" [guessed]) [])
        `shouldBe` branchOrTag

    it "neither credits nor misses a repository linked at a version by an http or a www address, which the code checks do not try" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in http://github.com/acme/sdk/tree/v1.2.0" [guessed]) [])
        `shouldBe` branchOrTag
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in www.github.com/acme/sdk/tree/v1.2.0" [guessed]) [])
        `shouldBe` branchOrTag

    it "neither credits nor misses a repository linked at a branch, whatever the letter case of its name" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/Acme/SDK/tree/main" [guessed]) [])
        `shouldBe` branchOrTag

    it "neither credits nor misses a repository linked at a version and also at a branch" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk/tree/v1.2.0 and https://github.com/acme/sdk/tree/main" [guessed]) [])
        `shouldBe` branchOrTag

    it "misses a guessed repository whose address at a branch stands inside a link to another site" $
      signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://example.com/?to=https://github.com/acme/sdk/tree/main" [guessed]) [])
        `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "neither credits nor misses a repository that a later comment of the grantee links at a branch" $
      signal SignalNamedVersion (factsOf ((reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]){contextLater = [ReportComment{reportId = 2, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = "It is on https://github.com/acme/sdk/tree/dev"}]}) [])
        `shouldBe` branchOrTag

    it "credits a later comment's link to a release of the repository, not of another one" $ do
      afterLater "Delivered: https://github.com/acme/sdk/releases/tag/v1.2.0" `shouldSatisfy` isYes
      afterLater "Delivered: https://github.com/acme/sdk-cli/releases/tag/v1.2.0" `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "credits a later comment's link to a tree at a version of two numbers, but not at a branch such as 1.12.x" $ do
      afterLater "Delivered: https://github.com/acme/sdk/tree/v1.2" `shouldSatisfy` isYes
      afterLater "Delivered: https://github.com/acme/sdk/tree/1.12.x" `shouldBe` branchOrTag

    it "credits a later comment's version of two numbers or name in code after release or tagged, and its link to a release's file, but neither the version of a tool nor a release of another repository" $ do
      map afterLater ["Release 1.2 of https://github.com/acme/sdk is out.", "acme/sdk is tagged `sdk-2026-11`.", "Delivered: https://github.com/acme/sdk/releases/download/v1.2.0/sdk.tgz"] `shouldSatisfy` all isYes
      map afterLater ["acme/sdk runs on Node 22.14.", "Release 1.2 of https://github.com/acme/sdk-cli is out."]
        `shouldBe` replicate 2 (No "The report names no tag or full commit that acme/sdk had by the time of the report.")

    it "credits a version that ends a sentence of a later comment, not one given for a longer name" $ do
      afterLater "acme/sdk is delivered as v1.2.0." `shouldSatisfy` isYes
      afterLater "Tagged v1.2.0, clone https://github.com/acme/sdk.git" `shouldSatisfy` isYes
      afterLater "acme/sdk-cli is delivered as v1.2.0." `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "credits a pull request written as owner/name#N on a line that speaks of a merge, into the repository or with no repository resolved" $ do
      signal SignalNamedVersion (factsOf (reviewOf [] "The SDK is merged in acme/sdk#12." [guessed]) []) `shouldSatisfy` isYes
      signal SignalNamedVersion (factsOf (reviewOf [] "The fix is merged in acme/sdk#12." []) []) `shouldSatisfy` isYes
      signal SignalNamedVersion (factsOf (reviewOf [] "See acme/sdk#3 for the design discussion." [guessed]) []) `shouldBe` No "The report names no tag or full commit that acme/sdk had by the time of the report."

    it "asks for no version of a repository that the report says was merged into another, once the version of that one is fixed" $ do
      let answer sdk body = signal SignalNamedVersion (factsOf (reviewOf [] body [guessed{targetRepo = "acme/cli"}, sdk]) [])
          unversioned names = No ("The report names no tag or full commit that " <> names <> " had by the time of the report.")
          merged =
            [ "| [`acme/cli`](https://github.com/acme/cli) | merged into `sdk` |"
            , "The cli repository was merged into https://github.com/acme/sdk."
            , "The `acme/cli` repo has been merged into the `acme/sdk` repository."
            , "acme/cli is now merged into acme/sdk."
            , "| Repository | State |\n| " <> T.replicate 400 "-" <> " | --- |\n| acme/cli | merged into acme/sdk |"
            ]
          others =
            [ "acme/cli is not merged into acme/sdk."
            , "acme/cli: its docs were merged into acme/sdk."
            , "old-cli was merged into acme/sdk."
            , "other/cli was merged into acme/sdk."
            , "acme/cli-repo was merged into acme/sdk."
            , "acme/cli was merged into acme/sdk.js."
            , "Work is in acme/cli.\nMerged into acme/sdk: the docs."
            , "Work is in acme/cli. Merged into acme/sdk: the docs."
            , "The wallet module of acme/cli was merged into acme/sdk."
            , "Once acme/cli is merged into acme/sdk, its tests move too."
            ]
      map (answer guessed{targetGuessed = False}) merged `shouldBe` (Yes "acme/sdk at the delivered versions" <$ merged)
      map (answer guessed{targetGuessed = False}) others `shouldBe` (unversioned "acme/cli" <$ others)
      map (answer guessed) ["acme/cli was merged into acme/sdk.", "acme/cli was merged into acme/sdk#12."]
        `shouldBe` [unversioned "acme/cli and acme/sdk", Yes "acme/sdk at the delivered versions"]

  describe "the signal that the report's links open" $ do
    let linkFound status found detail address = (check mempty "MS-EVIDENCE" status address detail){checkCode = found}
        gone = linkFound Fail (Just Absent) "The delivery report cites it, but the page is gone."
        private = linkFound Unverified (Just MaybePrivate) "GitHub does not show this repository; it may be private."
        walled = linkFound Unverified (Just SignIn) "the page asks for a sign-in"
        linksOpen = signal SignalLinksOpen . factsOf (reviewOf [] "" [])
        guide = "https://acme.io/guide"

    it "names a link that is gone, one to a file that a guessed commit lacks, one that may be private or one that asks for a sign-in" $ do
      linksOpen [gone guide] `shouldBe` No "https://acme.io/guide: The delivery report cites it, but the page is gone."
      linksOpen [linkFound Unverified (Just Absent) "The delivery report names this path, which is not in acme/sdk at abc1234def56." guide]
        `shouldBe` No "https://acme.io/guide: The delivery report names this path, which is not in acme/sdk at abc1234def56."
      linksOpen [private guide] `shouldBe` No "https://acme.io/guide: GitHub does not show this repository; it may be private."
      linksOpen [walled guide] `shouldBe` No "https://acme.io/guide: the page asks for a sign-in."

    it "passes over a link that could not be read and a pull request that was closed without being merged, whose page opens" $
      linksOpen
        [ linkFound Unverified Nothing "the page answered 503" guide
        , linkFound Fail (Just ClosedUnmerged) "The delivery report cites a pull request that was closed without being merged on 2026-08-06, before the report's last change." "https://github.com/acme/sdk/pull/7"
        ]
        `shouldBe` Yes "links that open"

    it "names the links of one cause together, and counts those that the item's line has no room for, but names one at least" $ do
      let pull number = "https://github.com/acme/ledger/pull/" <> number
          long name = "https://acme.io/" <> T.replicate 120 "a" <> name
          longest = "https://acme.io/" <> T.replicate 400 "a"
      linksOpen [private (pull "1"), gone guide, private (pull "2")]
        `shouldBe` No "https://github.com/acme/ledger/pull/1 and https://github.com/acme/ledger/pull/2: GitHub does not show this repository; it may be private. https://acme.io/guide: The delivery report cites it, but the page is gone."
      linksOpen (map (walled . long) ["1", "2", "3", "4", "5"])
        `shouldBe` No (long "1" <> ", " <> long "2" <> " and 3 more links: the page asks for a sign-in.")
      linksOpen [walled longest, walled guide] `shouldBe` No (longest <> " and 1 more link: the page asks for a sign-in.")

  describe "the signal that the report gives steps to build and test" $ do
    it "finds a pnpm command run across a workspace, and a package's script by its whole name" $
      map steps ["Validation: `pnpm -r build` runs clean.", "Validation: `pnpm daml:build` runs clean.", "Validation: `yarn test:unit` runs clean.", "Validation: `pnpm -r daml:test:unit` runs clean."]
        `shouldBe` [Yes "a build or test command (pnpm -r build)", Yes "a build or test command (pnpm daml:build)", Yes "a build or test command (yarn test:unit)", Yes "a build or test command (pnpm -r daml:test:unit)"]

    it "finds a task, a test or a program that deno runs" $
      map steps ["Run `deno task test:unit` before a release.", "Then deno test.", "Then deno run main.ts."]
        `shouldBe` [Yes "a build or test command (deno task test:unit)", Yes "a build or test command (deno test)", Yes "a build or test command (deno run)"]

    it "finds the commands of other tools in a code span or a code block" $ do
      [steps ("Run `" <> command <> "`.") | command <- ["make test", "sbt test", "npx hardhat test", "forge test", "./scripts/test.sh", "bash scripts/run.sh", "docker compose -f docker/compose.yml up -d"]]
        `shouldSatisfy` all isYes
      steps "The tests:\n\n```\n$ make test\n```" `shouldSatisfy` isYes

    it "finds the commands of .NET, Cabal, CMake and Nix that build or test, but takes none that installs, nor the words of a sentence on a Nix build" $ do
      map steps ["`dotnet test`", "`cabal build all`", "`cmake --build build`", "`ctest`", "`nix build .#sdk`", "`nix-build`", "`nix run .#test`", "`nix flake check`"] `shouldSatisfy` all isYes
      map steps ["`dotnet add package Acme.Sdk`", "`cabal install acme`", "The nix build is reproducible."] `shouldBe` replicate 3 (No "No build or test command is given in the report.")

    it "takes no words of a sentence for a command, and no title of a table row" $
      map steps ["We make test vectors for each case.", "| Daml build | passes |"] `shouldBe` replicate 2 (No "No build or test command is given in the report.")

    it "counts a link to a README section of steps" $
      steps "To run it, see https://github.com/acme/sdk/blob/main/README.md#quick-start." `shouldBe` Yes "a link to a README section of steps"

    it "names the README in its reason only when a README was read" $
      signal SignalTestSteps (factsOf (reviewOf [] "We make test vectors for each case." []) []){factsReadmes = Map.fromList [("acme/sdk", "Test vectors for each case.")]}
        `shouldBe` No "No build or test command is given, in the report or the README."

    it "cannot tell when the report names a README and none was read, or when a README could not be read" $ do
      steps "The steps are in the README." `shouldBe` stepsNotRead
      signal SignalTestSteps (factsOf (reviewOf [] "The SDK is delivered." [guessed]) []){factsUnreadReadmes = ["acme/sdk"]} `shouldBe` stepsNotRead

    it "cannot tell when the report links a docs site" $ do
      steps "Guide: https://docs.acme.io/quickstart" `shouldBe` stepsNotRead
      signal SignalTestSteps (factsOf (reviewOf [] "Guide: https://docs.acme.io/quickstart" []) []){factsReadmes = Map.fromList [("acme/sdk", "An SDK for the ledger.")]} `shouldBe` stepsNotRead
      steps "The docs are published at https://acme.github.io/sdk/" `shouldBe` stepsNotRead
      steps "The docs are at https://acme.io/docs." `shouldBe` stepsNotRead

  describe "the signal that the report states the Daml, Canton and toolchain versions" $ do
    it "finds the Daml SDK and Canton versions a sentence of the report states" $
      versions "Built with Daml SDK 3.4.9 and tested against Canton 3.5.7."
        `shouldBe` Yes "versions (Daml SDK 3.4.9 and Canton 3.5.7)"

    it "takes a toolchain only by its own name, not a participant node or a speed" $ do
      versions "The participant node 12 restarted, and we go 1.5 times faster on Canton 3.5.7."
        `shouldBe` Yes "versions (Canton 3.5.7)"
      versions "Node 1 and Node 2 restarted."
        `shouldBe` No "The report states no Daml SDK, Canton, Daml-LF or toolchain version."

    it "finds the Rust, Go and Node versions it states, a Rust version in bold too, and takes no rust-version key for one" $
      versions "Cargo.toml sets the rust-version, Rust **1.88**, and the CLI needs Go 1.22 and Node.js 22+."
        `shouldBe` Yes "versions (Rust 1.88, Go 1.22 and Node.js 22)"

    it "finds the Java and Python versions it states, a JDK's and NodeJS in one word too" $ do
      versions "The bindings need JDK 17 and Python >= 3.11, the codegen Java 21.0.2."
        `shouldBe` Yes "versions (JDK 17, Python >= 3.11 and Java 21.0.2)"
      versions "The CLI needs OpenJDK 21 and NodeJS v24."
        `shouldBe` Yes "versions (OpenJDK 21 and NodeJS v24)"

    it "reads the version of each toolchain in bold, after the word version, >= or a v, without a blank and down to its patch" $ do
      versions "**Node.js** >= 22.14.0, Go **v1.22.3** and **Rust 1.88+**."
        `shouldBe` Yes "versions (Node.js >= 22.14.0, Go v1.22.3 and Rust 1.88)"
      versions "Node version 22, Go >= 1.22 and Rust v1.88.1."
        `shouldBe` Yes "versions (Node version 22, Go >= 1.22 and Rust v1.88.1)"
      versions "Node v22.14, Go1.22 and Rust version 1.88."
        `shouldBe` Yes "versions (Node v22.14, Go1.22 and Rust version 1.88)"

    it "reads the version of Daml, Canton and Daml-LF in bold and after the word version, >= or a v, and none of a package whose name ends in daml or daml-lf" $ do
      versions "Built with **Daml SDK** 3.4.9 and tested against Canton **3.5.7**."
        `shouldBe` Yes "versions (Daml SDK 3.4.9 and Canton 3.5.7)"
      versions "The DARs need Daml SDK >= 3.4.9, Canton version 3.5.7, Daml-LF v2.1 and Node 24."
        `shouldBe` Yes "versions (Daml SDK >= 3.4.9, Canton version 3.5.7 and Daml-LF v2.1)"
      versions "Built with Daml 3.4.9 and daml-sdk 3.4.11 on Node 24."
        `shouldBe` Yes "versions (Daml 3.4.9 and daml-sdk 3.4.11)"
      versions "Release acme-daml v1.0 to npm on Node 24."
        `shouldBe` No "No Daml SDK, Canton or Daml-LF version is stated, only Node 24."
      versions "Release acme-daml-lf v2.1 to npm on Node 24."
        `shouldBe` No "No Daml SDK, Canton or Daml-LF version is stated, only Node 24."

    it "reads a version after a colon, inside the marks of bold or after them, and the sdk-version key of a daml.yaml" $ do
      versions "- **Daml SDK:** 3.4.9\n- **Canton**: 3.5.7"
        `shouldBe` Yes "versions (Daml SDK: 3.4.9 and Canton: 3.5.7)"
      versions "Node.js: 24, Go: 1.22 and **Rust:** 1.88."
        `shouldBe` Yes "versions (Node.js: 24, Go: 1.22 and Rust: 1.88)"
      versions "`daml.yaml` sets `sdk-version: 3.4.9`."
        `shouldBe` Yes "versions (sdk-version: 3.4.9)"

    it "reads a version in backticks and in the row of a table, and takes the version of a scoped package for none" $ do
      versions "Built with `Daml SDK` 3.4.9 and Canton `3.5.7`."
        `shouldBe` Yes "versions (Daml SDK 3.4.9 and Canton 3.5.7)"
      versionsWithReadme "| Tool | Version |\n| --- | --- |\n| Daml SDK | 3.4.9 |\n| Node.js | `22` |" "The CLI is delivered."
        `shouldBe` Yes "versions (Daml SDK 3.4.9 and Node.js 22)"
      map versions ["Published as @acme/sdk 0.4.0.", "| `@acme/sdk` | 0.4.0 |"]
        `shouldSatisfy` all (== No "The report states no Daml SDK, Canton, Daml-LF or toolchain version.")

    it "reads the version of Splice, dpm and the SDK too, in two parts or three, and the words Ledger API v2 and MSRV" $ do
      versions "Needs Splice v0.5.1, dpm version 1.0.2 and SDK > 3.4."
        `shouldBe` Yes "versions (Splice v0.5.1, dpm version 1.0.2 and SDK > 3.4)"
      versions "Speaks the Ledger API v2 and LF 2.1, with an MSRV of 1.88."
        `shouldBe` Yes "versions (Ledger API v2, LF 2.1 and MSRV)"

    it "cannot tell when the versions may be in docs it did not read: a README the report names, one that could not be read, or a docs site" $ do
      versions "Install it as the README says." `shouldBe` CannotTell
      versions "Install them as the packages' READMEs say." `shouldBe` CannotTell
      signal SignalVersionsStated (factsOf (reviewOf [] "The SDK is delivered." [guessed]) []){factsUnreadReadmes = ["acme/sdk"]} `shouldBe` CannotTell
      versions "The docs are at https://acme.github.io/sdk/." `shouldBe` CannotTell
      versions "The docs are at https://acme.io/docs." `shouldBe` CannotTell
      versions "Compatibility: https://acme.github.io/sdk/compatibility" `shouldBe` CannotTell
      versionsWithReadme "A Rust SDK for the ledger." "The docs are at https://docs.acme.io." `shouldBe` CannotTell

    it "cannot tell when one README was read and another could not be read" $
      signal SignalVersionsStated (factsOf (reviewOf [] "The SDK is delivered." [guessed]) []){factsReadmes = Map.fromList [("acme/cli", "A CLI for the ledger.")], factsUnreadReadmes = ["acme/sdk"]} `shouldBe` CannotTell

    it "takes a version the report states, though a README and a docs site it names were not read" $
      versions "Built with Daml SDK 3.4.9, as the README and https://docs.acme.io say." `shouldBe` Yes "versions (Daml SDK 3.4.9)"

    it "names the README in its reason only when a README was read" $ do
      versions "The SDK is delivered."
        `shouldBe` No "The report states no Daml SDK, Canton, Daml-LF or toolchain version."
      versionsWithReadme "A Rust SDK for the ledger." "The SDK is delivered."
        `shouldBe` No "The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version."

    it "does not take a README the report names for unread when one was read" $
      versionsWithReadme "A Rust SDK for the ledger." "Install it as the README says."
        `shouldBe` No "The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version."

    it "counts a toolchain's version, in the README too, where the report names no Daml code" $ do
      versionsWithReadme "Requires Node 24." "The CLI is delivered." `shouldBe` Yes "versions (Node 24)"
      versionsWithReadme "The Daml models build on Node 24." "The CLI is delivered." `shouldBe` Yes "versions (Node 24)"
      versions "Tested against Canton 3.5.7 with Rust 1.88." `shouldBe` Yes "versions (Canton 3.5.7 and Rust 1.88)"

    it "gives a version that the report and the README both state once, also when one of them wraps it over lines" $ do
      versionsWithReadme "Tested against Canton 3.5.7 on Node 24." "Built for Canton 3.5.7 on Node 24."
        `shouldBe` Yes "versions (Canton 3.5.7 and Node 24)"
      versionsWithReadme "Tested against Canton\n3.5.7 on Node\n24." "Built for Canton 3.5.7 on Node 24."
        `shouldBe` Yes "versions (Canton 3.5.7 and Node 24)"

    it "asks a report on Daml code for a Daml SDK, Canton or Daml-LF version, which a toolchain's alone does not give, even where the report links a docs site and the README names a guide for contributors" $ do
      versionsWithReadme "Requires Node 24. The set-up is in CONTRIBUTING.md." "Install it as a dpm component; the reference docs are at https://docs.acme.io."
        `shouldBe` No "No Daml SDK, Canton or Daml-LF version is stated, only Node 24."
      versionsWithReadme "Requires Node.js 22+." "Install it as a dpm component on Node.js 22+."
        `shouldBe` No "No Daml SDK, Canton or Daml-LF version is stated, only Node.js 22."
      map versions ["The Daml models build on Node 24.", "The DAR builds on Node 24.", "The DARs build on Node 24."]
        `shouldSatisfy` all (== No "No Daml SDK, Canton or Daml-LF version is stated, only Node 24.")
      versions "The DAR builds with an MSRV of 1.88."
        `shouldBe` No "No Daml SDK, Canton or Daml-LF version is stated, only MSRV."
      versions "The script builds the DAR with Daml SDK 3.4.11 and needs Node.js 22+."
        `shouldBe` Yes "versions (Daml SDK 3.4.11)"

    it "names the first three versions of a report that states more" $ do
      versions "The dpm component runs on Node 20, Node 22, Node 24 and Go 1.22."
        `shouldBe` No "No Daml SDK, Canton or Daml-LF version is stated, only Node 20, Node 22 and Node 24."
      versions "Runs on Daml SDK 3.4.9, Canton 3.5.7, Splice 0.5.1 and dpm 1.0.2."
        `shouldBe` Yes "versions (Daml SDK 3.4.9, Canton 3.5.7 and Splice 0.5.1)"

    it "takes a site of the network's own for no docs that can hold the versions, though it may hold the steps" $ do
      versions "Built on https://docs.digitalasset.com/build/3.4/index.html."
        `shouldBe` No "The report states no Daml SDK, Canton, Daml-LF or toolchain version."
      steps "Built on https://docs.digitalasset.com/build/3.4/index.html." `shouldBe` stepsNotRead

    it "cannot tell when the report names a compatibility document, unless it is the network's own" $ do
      versions "See `docs/tokens.md#v2-release-compatibility` for what each release supports."
        `shouldBe` CannotTell
      versions "See `COMPATIBILITY.md` for what each release supports."
        `shouldBe` CannotTell
      versions "See `compatibility-matrix.md` for what each release supports."
        `shouldBe` CannotTell
      versions "See https://acme.io/compatibility for what each release supports."
        `shouldBe` CannotTell
      versions "Canton's matrix: https://docs.digitalasset.com/overview/3.4/compatibility.html"
        `shouldBe` No "The report states no Daml SDK, Canton, Daml-LF or toolchain version."

    it "cannot tell when the README names a guide for contributors to the set-up, which a heading, a proposal to the Fund and the rules for a pull request are not" $ do
      let noVersion = No "The report and the README state no Daml SDK, Canton, Daml-LF or toolchain version."
      map (`versionsWithReadme` "The CLI is delivered.") ["[Contributing Guide](docs/CONTRIBUTING.md): development setup", "See docs/development-guide.md.", "The set-up is in CONTRIBUTING_GUIDE.md.", "## Contributing\n\nPull requests are welcome.", "The grant: proposals/development-fund-acme.md", "Pull requests are welcome, see CONTRIBUTING.md."]
        `shouldBe` replicate 3 CannotTell <> replicate 3 noVersion

    it "cannot tell for a change to Canton, Splice or Daml, though the report states a toolchain or links an attached file, a mirror or the Fund's own repository too, and asks for the versions of any other repository" $ do
      filter ((/= CannotTell) . versions) ["Merged in https://github.com/canton-network/splice/pull/7. The recording: https://github.com/user-attachments/assets/abc", "The DARs of https://github.com/digital-asset/daml/pull/7 build on Node 24.", "https://github.com/digital-asset/canton/commit/abc1234, first in https://github.com/acme/Canton, for https://github.com/canton-foundation/canton-dev-fund/issues/1"]
        `shouldBe` []
      filter ((/= No "The report states no Daml SDK, Canton, Daml-LF or toolchain version.") . versions) ["The contracts: https://github.com/acme/daml", "The dApp: https://github.com/canton-network/splice-voting-dapp", "The course: https://github.com/digital-asset/learn-daml", "The client https://www.npmjs.com/package/@acme/client works around https://github.com/digital-asset/daml/issues/7.", "The SDK https://github.com/acme/sdk needs https://github.com/canton-network/splice/pull/7."]
        `shouldBe` []

    it "takes the word compatibility alone for no document" $
      versions "Compatibility with other wallets is tested."
        `shouldBe` No "The report states no Daml SDK, Canton, Daml-LF or toolchain version."

    it "cannot tell on Daml code that states only a toolchain version when a compatibility document or a README it did not read may hold the rest" $ do
      versionsWithReadme "Requires Node 24." "Install it as a dpm component; `docs/compatibility.md` lists what it supports."
        `shouldBe` CannotTell
      versions "Install it as a dpm component on Node 24, as the README says." `shouldBe` CannotTell

  describe "the signal that the README agrees with the delivery" $ do
    it "reads a sentence on work still to come as stale only when it names a release or a milestone" $ do
      readme "The V1 lane is for assets that have not yet published V2 interfaces." `shouldBe` Yes "a README with no stale status line"
      readme "The crates.io release is not yet out." `shouldBe` No "The README still says the work is to come, on line 1: \"The crates.io release is not yet out.\"."
      readme "The wallet is not yet on DevNet." `shouldBe` No "The README still says the work is to come, on line 1: \"The wallet is not yet on DevNet.\"."

    it "reads each word for a release, a milestone or where a release goes" $
      map readme ["The npm package is coming soon.", "TODO: publish on PyPI.", "The crate is not yet on crates.io.", "The SDK is not yet released.", "Milestone 1 is work in progress.", "The wallet is not yet on MainNet.", "The faucet is not yet on TestNet."]
        `shouldSatisfy` all (noWith "The README still says the work is to come, on line 1")

    it "takes no sentence on another milestone than the one under review for stale" $
      readme "Milestone 2 is not yet started." `shouldBe` Yes "a README with no stale status line"

    it "quotes the sentence of a long line that says the release is still to come" $ do
      readme "> **Status: Milestone 1 code-complete.** Every deliverable is verified. The remaining step before the submission is the first crates.io release."
        `shouldBe` No "The README still says the work is to come, on line 1: \"The remaining step before the submission is the first crates.io release.\"."
      readme "The npm package, e.g. for Node 22, is not yet out." `shouldSatisfy` noWith "on line 1: \"The npm package, e.g. for Node 22, is not yet out.\""
      readme "**Remaining work.** The guides cover the whole milestone." `shouldBe` Yes "a README with no stale status line"

    it "reads a sentence wrapped over lines, also in a quote or a list item, whole and from the line it starts on, and no heading, code fence or list item into another" $ do
      readme "The SDK is ready.\nThe crates.io release is\nnot yet out." `shouldSatisfy` noWith "on line 2: \"The crates.io release is not yet out.\""
      readme "## Status\nThe crates.io release is not yet out.\n```\nnpm test\n```\nThe npm release is not yet out." `shouldSatisfy` noWith "on line 2: \"The crates.io release is not yet out.\"; on line 6: \"The npm release is not yet out.\""
      readme "> **Status:** the npm release\n> is not yet out." `shouldSatisfy` noWith "on line 1: \"Status: the npm release is not yet out.\""
      readme "- The npm release\n  is not yet out." `shouldSatisfy` noWith "on line 1: \"The npm release is not yet out.\""
      readme "- Publish to npm\n- TODO: write the guide" `shouldBe` Yes "a README with no stale status line"

    it "reads no fenced code and no hidden comment, and a wrapped line that starts with an issue's number as part of its sentence" $ do
      map readme ["Run it:\n\n```\nnpm run todo\n```", "<!-- TODO: add the npm badge -->\n# Acme SDK"] `shouldSatisfy` all isYes
      readme "The npm release waits on\n#12 and is not yet out." `shouldSatisfy` noWith "on line 1: \"The npm release waits on #12 and is not yet out.\""

    it "takes no word of a link's address for one of the sentence" $
      readme "TODO: describe the [crate](https://crates.io/crates/acme)." `shouldBe` Yes "a README with no stale status line"

    it "gives the line as the README has it, below a hidden comment or an underlined heading, in a quote too" $
      map readme ["<!-- the\nbadges -->\nThe npm release is not yet out.", "Status\n------\nThe npm release is not yet out.", "> Status\n> ===\n> The npm release is not yet out."]
        `shouldSatisfy` all (noWith "on line 3: \"The npm release is not yet out.\"")

    it "keeps apart what a list item, a table row, a heading, a code fence or a blank line divides" $ do
      [readme (mark <> "Publish to npm\n" <> mark <> "TODO: write the guide") | mark <- ["* ", "+ ", "1. ", "1) ", "| ", "## "]]
        `shouldSatisfy` all isYes
      map readme ["Publish to npm\n## TODO", "Package | State\n--- | ---\nnpm client | released\nGuide | TODO", "Publish to npm\n~~~\nTODO\n~~~", "- Publish to npm\n  ```\n  TODO\n  ```", "- Publish to npm\n  - TODO: write the guide", "Publish to npm\n\nTODO: write the guide", "Publish to npm\r\n\r\nTODO: write the guide", "> Publish to npm\n>\n> TODO: write the guide"]
        `shouldSatisfy` all isYes

    it "marks where it cuts a long sentence it quotes" $ do
      let sentence = "The crates.io release is not yet out, " <> T.replicate 20 "and more words " <> "follow."
      readme sentence `shouldBe` No ("The README still says the work is to come, on line 1: \"" <> T.take 159 sentence <> "…\".")

    it "names the repository of each stale README once it read several" $ do
      let stale = "The SDK is ready.\n\nThe npm release is not yet out."
      docsMatch [("acme/cli", "The CLI is ready."), ("acme/sdk", stale)] []
        `shouldBe` No "The README of acme/sdk still says the work is to come, on line 3: \"The npm release is not yet out.\"."
      docsMatch [("acme/cli", "The crates.io release is not yet out."), ("acme/sdk", stale)] []
        `shouldBe` No "The README of acme/cli still says the work is to come, on line 1: \"The crates.io release is not yet out.\". The README of acme/sdk still says the work is to come, on line 3: \"The npm release is not yet out.\"."

    it "finds nothing stale in an empty README" $
      readme "" `shouldBe` Yes "a README with no stale status line"

    it "takes a version called unreleased for a stale status, and not a changelog's heading, its section or a link to it" $ do
      readme "| SDK version | Canton version |\n|---|---|\n| 0.1.x (unreleased) | 3.5.7 |"
        `shouldBe` No "The README still says the work is to come, on line 3: \"| 0.1.x (unreleased) | 3.5.7 |\"."
      map readme ["## [Unreleased]", "Add a line to the `Unreleased` section.", "See https://github.com/acme/sdk/blob/main/CHANGELOG.md#unreleased."]
        `shouldBe` replicate 3 (Yes "a README with no stale status line")

    it "cannot tell when no README was read, unless the setting names were checked" $ do
      docsMatch [] [] `shouldBe` CannotTell
      docsMatch [] [check mempty "MS-NAMES" Pass "acme/sdk" "The README's settings are read by the code: A_B."] `shouldBe` Yes "a README with no stale status line"

    it "agrees when a README was read and its setting names passed too" $
      docsMatch [("acme/sdk", "The SDK is ready.")] [check mempty "MS-NAMES" Pass "acme/sdk" "The README's settings are read by the code: A_B."]
        `shouldBe` Yes "a README with no stale status line"

    it "cannot tell when the setting names failed only at a guessed commit, unless the README says the release is still to come" $ do
      let atGuess = check mempty "MS-NAMES" Unverified "acme/sdk" "The README tells users to set PARTY, which the delivered code does not read."
      docsMatch [("acme/sdk", "The SDK is ready.")] [atGuess] `shouldBe` CannotTell
      docsMatch [("acme/sdk", "The crates.io release is not yet out.")] [atGuess] `shouldSatisfy` noWith "on line 1: \"The crates.io release is not yet out.\""

    it "quotes the README's sentence first, then points to the finding on the setting names the code does not read" $ do
      let unread = check mempty "MS-NAMES" Fail "acme/sdk" "The README tells users to set PARTY, which the delivered code does not read."
      docsMatch [("acme/sdk", "The crates.io release is not yet out.")] [unread]
        `shouldBe` No "The README still says the work is to come, on line 1: \"The crates.io release is not yet out.\". The docs and the code do not agree on environment variable names; see 1 MS-NAMES finding."

    it "points to the failed MS-NAMES checks by their rule and count, not to a passing one, and leaves their words to their findings" $
      docsMatch [] [check mempty "MS-NAMES" Pass "acme/sdk" "The README's settings are read by the code: A_B.", check mempty "MS-NAMES" Fail "acme/cli" "The README tells users to set PARTY, which the delivered code does not read.", check mempty "MS-NAMES" Fail "acme/sdk" "The README tells users to set TOKEN, which the delivered code does not read."]
        `shouldBe` No "The docs and the code do not agree on environment variable names; see 2 MS-NAMES findings."

    it "says apart that the docs leave out what the delivered tests need" $ do
      let unread = check mempty "MS-NAMES" Fail "acme/sdk" "The README tells users to set PARTY, which the delivered code does not read."
          needed = (check mempty "MS-NAMES" Fail "acme/sdk: environment its tests read" "SANDBOX_DAR is needed by 1 test of tests/live.rs, and neither the README nor the delivery report names it."){checkCode = Just Undocumented}
      docsMatch [] [needed] `shouldBe` No "The README and the report leave out environment variables the tests need; see 1 MS-NAMES finding."
      docsMatch [] [needed, unread]
        `shouldBe` No "The docs and the code do not agree on environment variable names; see 1 MS-NAMES finding. The README and the report leave out environment variables the tests need; see 1 MS-NAMES finding."

  describe "the signal that a paragraph on security has something a reader can open" $ do
    let noReview = No "No paragraph of the report says, with a link, how security was reviewed or what was found."

    it "takes no e-mail address and no place on the page, which GitHub links too, for a link to the review" $ do
      map (answerTo SignalSecurityReview) ["Report vulnerabilities to security@acme.io.", "Vulnerabilities: see [the contacts](#contacts)."]
        `shouldBe` replicate 2 noReview
      answerTo SignalSecurityReview "Report vulnerabilities to security@acme.io. The review: https://acme.io/threat-model.pdf"
        `shouldBe` Yes "a paragraph on security, with a link"

    it "credits a paragraph on the security review that holds a link" $
      signal SignalSecurityReview (factsOf (reviewOf [] "The SDK is published.\n\nSecurity review: https://acme.io/threat-model.pdf; two medium findings fixed." []) [])
        `shouldBe` Yes "a paragraph on security, with a link"

    it "credits a paragraph on a penetration test that holds a link, by each of its names" $
      [answerTo SignalSecurityReview ("The " <> name <> " of the wallet: https://acme.io/report") | name <- ["penetration test", "pen-test", "pentest"]]
        `shouldBe` replicate 3 (Yes "a paragraph on security, with a link")

    it "takes no address inside code for a link to the review" $
      answerTo SignalSecurityReview "Security review: the scanner posts its findings to `https://acme.io/api/findings`."
        `shouldBe` noReview

    it "takes neither the link of an audit trail nor one in another paragraph than the review's" $
      map (answerTo SignalSecurityReview) ["The audit trail: https://acme.io/trail", "The internal security review is recorded here:\n\n- [Issue 7](https://github.com/acme/sdk/issues/7)"]
        `shouldBe` replicate 2 noReview

  describe "the signal that the report gives the audit report" $ do
    let noReport = "No paragraph of the report speaks of an audit and gives a PDF of the audit report."

    it "takes a PDF, in any letter case, or the ID of a finding in a paragraph on the audit, and no other link there, no severity, no PDF further on and none beside an audit trail" $ do
      map (answerTo SignalAuditReport) ["Audited by Acme Security: [the report](audit/report.PDF)", "The audit found ACM-01-003, now fixed.", "**Audit status:** complete, [final report](https://acme.io/final.pdf)", "- Auditing firm: Acme Security\n- Final report: https://acme.io/final.pdf", "- [Audit_Report.pdf](https://acme.io/files/7)", "- [AuditReport.pdf](https://acme.io/files/7)"]
        `shouldBe` replicate 6 (Yes "a paragraph on the audit, with a PDF or the ID of a finding")
      filter ((/= No noReport) . answerTo SignalAuditReport) ["Audited by Acme Security: https://acme.io/summary", "The audit found two high issues.", "Audited by Acme Security.\n\nThe report: https://acme.io/report.pdf", "The audit trail is described in trail.pdf.", "Internal security audit: https://acme.io/notes.pdf", "The SDK is published."]
        `shouldBe` []

    it "cannot tell when the milestone is an audit and a paragraph on it has another link or a severity, or one on a security review a PDF, so that the ask does not stop the review" $ do
      let delivered body = signal SignalAuditReport (factsOf (reviewOf ["An independent security review or audit of the SDK"] body []) [])
      map delivered ["The audit is done.\n\nAudited by Acme Security: https://acme.io/summary", "The audit found two high issues.", "Security review by Acme Security: https://acme.io/review.pdf", "The audit is done.", "Security review: https://acme.io/review", "The SDK is released."]
        `shouldBe` replicate 3 (Unclear noReport) <> replicate 3 (No noReport)

  describe "the condition that the criteria ask for steps a reviewer can reproduce" $
    it "holds for work that can be reproduced or followed from its docs, and not for a guide, the CN Quickstart or defects" $ do
      filter (not . saysReproducible) ["Reproducible build from a clean clone", "Step-by-step commands from a clean clone", "A quick start from a clean clone", "The example runs from the docs alone", "A new developer can run the example from the docs alone", "A reviewer can build the project"]
        `shouldBe` []
      filter saysReproducible ["Getting started guide for the API is published", "CN Quick Start", "Runs on the cn-quickstart", "reproducible defects"]
        `shouldBe` []

  describe "the condition that the milestone publishes a package" $ do
    it "holds for a package on a registry, and not where npm or Maven is the tool that builds or tests" $ do
      filter (not . publishesPackage) ["Publish the SDK to npm, tested on Node 22.14", "The package is on npm", "Publish the SDK to npm v1.0.0", "Published on Maven Central", "A Maven Central release of the bindings", "Publish the bindings to Maven", "Publish the Maven artifacts", "Helm charts in a helm registry", "Publish v1.0 of the SDK", "Publish it on npm" <> T.replicate 5_000 " " <> "today"]
        `shouldBe` []
      filter publishesPackage ["npm ci && npm test passes", "npm ci && npm run build && npm test passes on Node.js 22", "CI runs npm audit", "Works with npm 10", "Works with npm version 10", "Works with npm >= 10", "Works with npm ≥ 10", "The project builds with Maven"]
        `shouldBe` []

    it "holds for a report that names a package version, or says a package was published or released, by each word for one, or anything on a registry" $ do
      reportsPackage "Install `@acme-labs/core@1.2.3`." `shouldBe` True
      filter (not . reportsPackage) [word <> " published" | word <- ["package", "packages", "component", "components", "binary", "binaries", "library", "libraries", "crate", "crates", "image", "images"]]
        `shouldBe` []
      filter (not . reportsPackage) ["The **DPM component** is published for all three platforms.", "The team released the CLI binaries.", "We released notarized binaries.", "The SDK is published to the **npm** registry.", "Released on PyPI under the MIT licence.", "The packages are published under the `@acme` scope.", "The library is released under the Apache 2.0 licence on npm."]
        `shouldBe` []

    it "does not hold for a report that says a package is not published, nor for steps in a README, an npm command or code opened under a licence" $ do
      filter reportsPackage ["The package is **not** published yet.", "The package cannot be published yet.", "The package was never published.", "The package isn't published yet.", "The package isn\x2019t published yet.", "No package was published.", "It ships without a published package.", "It is neither built nor published as a package.", "The unpublished package is in the repository."]
        `shouldBe` []
      filter reportsPackage ["Published steps for every library in the README.", "- The docs are published\n- The library is released under the MIT licence\n- The tests run with npm", "Before a release run `npm test`.", "The library is **released** under the MIT licence. Its tests run with npm.", "The library is released under the MIT licence and is built with pnpm.", "All packages are published as open source.", "The library is released under MIT. Components are listed in the README."]
        `shouldBe` []

  describe "namesPublishedVersion" $
    it "is true for the delivery's own version beside a word for publishing it, and not for a licence's, the platform's or a line of versions" $
      map namesPublishedVersion ["Version 1.2.0 is published on npm.", "The SDK was released as v0.4.", "v1.0.0-rc.1 is published on npm.", "Released under Apache 2.0.", "Published with support for Canton 3.4.", "Released for the 3.4.x line."]
        `shouldBe` [True, True, True, False, False, False]

  describe "the signals that ask for a link beside a performance run and a usage number" $
    it "count a link, in any letter case, in the paragraph of the run and on the line of the number, and none further on" $ do
      let asked signalled = map (answerTo signalled)
      asked SignalPerformanceRun ["Throughput of 40 a second.\nHTTPS://acme.io/run", "Throughput of 40 a second.\n\nhttps://acme.io/run"]
        `shouldBe` [Yes "a measure of performance (Throughput), with a link", No "No metric, duration, environment or log is given for the performance run."]
      asked SignalUsageSources ["It has 1,200 active users: HTTPS://acme.io/stats", "It has 1,200 active users.\nhttps://acme.io/stats"]
        `shouldBe` [Yes "a source next to each usage number found", No "No source is given for 1 sentence with a usage number, for example: It has 1,200 active users."]

  describe "the signals that read the report, a later comment or a README" $
    it "take an update ID, a CI run, a release and a command that a reader sees, and none that an HTML comment hides" $ do
      let answers written =
            [ nodeSteps ("It ran on LocalNet. " <> written "1220abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456789")
            , nodeSteps ("It ran on LocalNet. " <> written "https://github.com/acme/kit/actions/runs/7")
            , afterLater ("Delivered: " <> written "https://github.com/acme/sdk/releases/tag/v1.2.0")
            , signal SignalTestSteps (factsOf review []){factsReadmes = Map.singleton "acme/sdk" (written "cargo test")}
            ]
          review = reviewOf [] "" []
      answers id `shouldSatisfy` all isYes
      answers (\text -> "<!-- " <> text <> " -->") `shouldSatisfy` (not . any isYes)

  describe "the signal that the report shows a sample run or its output" $
    it "takes a screenshot, in Markdown or in HTML, and no sentence that only says what the program prints" $ do
      map (answerTo SignalSampleOutput) ["Output of `acme balance`: ![The balance and owner](https://acme.io/balance.png)", "<img width=\"600\" alt=\"The balance\" src=\"https://acme.io/balance.png\">"]
        `shouldBe` replicate 2 (Yes "a screenshot")
      answerTo SignalSampleOutput "The CLI prints the balance and owner of each holding."
        `shouldBe` No "No sample run, output or screenshot is given."

  describe "the signal that the report shows the wallet flow working" $ do
    let onDevNet flow = answerTo SignalWalletShown (flow <> ": Connect and sign on DevNet.")
        noneNamed = No "The report speaks of a wallet, but does not say which one the flow was tested with."
        namesNone flow = onDevNet flow == noneNamed

    it "takes a wallet the report names, and no flow that only works or was only tested with any wallet" $ do
      filter (not . isYes . onDevNet) ["Tested with the Acme wallet", "The dApp works with the Acme wallet", "Tested with all three wallets: Acme, Beta and Gamma", "The dApp works with any CIP-0103 wallet (tested with the Acme wallet)"]
        `shouldBe` []
      filter (not . namesNone) [flow <> wallets | flow <- ["The dApp works with ", "Tested with "], wallets <- ["any wallet", "**any** wallet", "every wallet", "each wallet", "all wallets", "any CIP-0103 wallet", "any CIP-0103 compatible wallet", "any wallet (TestNet)"]]
        `shouldBe` []
      answerTo SignalWalletShown "Tested with the Acme wallet."
        `shouldBe` No "The report says which wallet the flow was tested with, but the same paragraph does not say on which network or show connect, sign and the result."

    it "takes the wallets listed after the word for one, and what a wallet or its flow was tested with" $ do
      filter (not . isYes . onDevNet) ["The dApp writes through a CIP-0103 wallet (Loop, Console, WalletConnect)", "It connects a wallet (`acme-gateway`, `Loop`, `beta-gateway`, `Console`)", "Wallets: [Acme-Pay Mobile](https://acme.io) and **Éclair**", "- DevNet\n    - Wallets: Cipher & Loop", "The wallet, verified with Loop", "Wallets tested: Loop, Console", "**Wallets Demonstrated With**: Loop"]
        `shouldBe` []
      filter (not . isYes . onDevNet) ["The wallet " <> between <> " tested with Loop" | between <- ["flow is", "flows are", "integration was", "integrations were", "support has been", "connection was", "signatures have been"]]
        `shouldBe` []

    it "takes no network, CIP, tool, step of the flow, hook, list of examples or single name for a wallet, and nothing that other work was tested with" $ do
      filter (not . namesNone) ["Any CIP-0103 wallet (e.g. Loop, Console)", "The wallet hook useWallet (React, Vue)", "Any wallet (CIP-0103, WalletConnect)", "Any wallet (CIP0103, WalletConnect)", "The wallet (Phase 2)", "The wallet: Connect, Send, Settle", "The wallet: Signing, Settling", "The wallet was tested with DevNet", "The wallet page was tested with Node 22", "The wallet flow was tested with Node 22", "The wallet flow was tested with Playwright", "It works with any wallet. Tested with Node 22", "It works with any wallet. Integration was tested with Node 22", "- Connect a wallet\n- Tested with Node 22"]
        `shouldBe` []
      filter (not . namesNone) ["Any wallet: " <> opening <> " Loop, Console" | opening <- ["For example", "such as", "Like", "Including"]]
        `shouldBe` []

    it "takes the network and connect or sign from the paragraphs that name the wallet and a recording, but no picture, from anywhere, and names only what is missing" $ do
      let shown = answerTo SignalWalletShown
          withAcme = map ("Tested with the Acme wallet" <>)
          without gap = No ("The report says which wallet the flow was tested with, but the same paragraph does not " <> gap <> ".")
      filter (not . isYes . shown) (withAcme [" on DevNet: connect.", " on DevNet: sign.", " on DevNet.\n\nThe recording: https://www.loom.com/share/abc123", " on DevNet.\n\nTested with the Beta wallet: sign.", " on DevNet: ![the flow](https://acme.io/flow.gif)"])
        `shouldBe` []
      filter ((/= without "say on which network") . shown) ("It connects a wallet (Loop, Console)." : withAcme [": connect and sign.", ".\n\nThe recording, on DevNet: https://www.loom.com/share/abc123"])
        `shouldBe` []
      map shown (withAcme [" on DevNet by design.", " on DevNet.\n\n![The dashboard](https://github.com/user-attachments/assets/abc)"])
        `shouldBe` replicate 2 (without "show connect, sign and the result")
      shown "Tested with the Acme wallet.\n\nConnect and sign on DevNet." `shouldBe` without "say on which network or show connect, sign and the result"

    it "says of a report without a flow only that it speaks of a wallet, and that no wallet is named where it has no word for one" $ do
      answerTo SignalWalletShown "Wallet methods moved into the core SDK."
        `shouldBe` noneNamed
      answerTo SignalWalletShown "The SDK is published."
        `shouldBe` No "The report does not say which wallet the flow was tested with, or show it."

  describe "the signal that the report gives a video or screenshots of the flows" $
    it "takes a video attached to a GitHub comment, a screenshot in Markdown or in HTML, and no sentence that only says what the app does" $ do
      map (answerTo SignalRecording) ["![The flow](https://acme.io/flow.png)", "<img width=\"600\" alt=\"The flow\" src=\"https://acme.io/flow.png\">"]
        `shouldBe` replicate 2 (Yes "a screenshot")
      answerTo SignalRecording "Demo of the install flow: https://github.com/user-attachments/assets/7d9c1e52-1a2b-4c3d-9e8f-0a1b2c3d4e5f"
        `shouldBe` Yes "a recording"
      answerTo SignalRecording "The recording is available on request: https://youtu.be/abc123"
        `shouldBe` No "No video or screenshot of the flows is given."
      answerTo SignalRecording "The app installs on iOS and Android and sends push notifications."
        `shouldBe` No "No video or screenshot of the flows is given."

  describe "the signal that the report links the upstream pull requests" $ do
    it "takes pull requests given as short references, and no sentence that only says the work went upstream" $ do
      answerTo SignalUpstreamPrs "Upstream: digital-asset/daml#21034, and the CIP in canton-foundation/cips#120."
        `shouldBe` Yes "the pull requests"
      answerTo SignalUpstreamPrs "The fix was contributed upstream to the Daml SDK."
        `shouldBe` No "No pull request is linked."

    it "names each pull request that was closed without being merged, and none that the report itself calls closed, nor an amendment to the proposal" $ do
      let pull number = "https://github.com/acme/sdk/pull/" <> number
          closed status number = (check mempty "MS-EVIDENCE" status (pull number) "closed without merging"){checkCode = Just ClosedUnmerged}
          pulls = signal SignalUpstreamPrs . factsOf (reviewOf [] (T.unlines (map pull ["1", "2", "3"])) [])
      pulls [closed Fail "1"]
        `shouldBe` Unclear "The report cites 1 pull request that was closed without being merged: https://github.com/acme/sdk/pull/1."
      pulls [closed Fail "1", check mempty "MS-EVIDENCE" Pass (pull "2") "the pull request is merged", closed Unverified "3"]
        `shouldBe` Unclear "The report cites 2 pull requests that were closed without being merged: https://github.com/acme/sdk/pull/1 and https://github.com/acme/sdk/pull/3."
      pulls [closed Pass "1"] `shouldBe` Yes "the pull requests"
      pulls [(closed Fail "1"){checkSubject = pullAddress 31}] `shouldBe` Yes "the pull requests"

    it "counts the closed pull requests that the item's line has no room for" $ do
      let address n = "https://github.com/canton-network/splice/pull/" <> T.pack (show (n :: Int))
          closed n = (check mempty "MS-EVIDENCE" Fail (address n) "closed without merging"){checkCode = Just ClosedUnmerged}
      signal SignalUpstreamPrs (factsOf (reviewOf [] "" []) (map closed [1001 .. 1009]))
        `shouldBe` Unclear ("The report cites 9 pull requests that were closed without being merged: " <> T.intercalate ", " (map address [1001 .. 1005]) <> " and 4 more pull requests.")

  describe "the signal that the report says which part, period or tier is claimed" $
    it "takes the tier and the amount claimed, and not the word first alone" $ do
      answerTo SignalPartClaimed "This report claims the first tier: 50,000 CC for two teams."
        `shouldBe` Yes "an amount (50,000 CC) and a part named (first tier)"
      answerTo SignalPartClaimed "This is the first release of the client, and two teams use it."
        `shouldBe` No "The report does not say which part, period or tier is claimed."

  describe "the signal that the report links what was done in the maintenance period" $
    it "takes pull requests on a line that names the dependency updates, and no counts without a link" $ do
      answerTo SignalMaintenanceLines "Dependency updates this quarter: https://github.com/acme/sdk/pull/41 and https://github.com/acme/sdk/pull/43"
        `shouldBe` Yes "a pull request, linked where maintenance or a fix is named"
      answerTo SignalMaintenanceLines "Uptime was 99.9% this quarter, and 14 issues were closed."
        `shouldBe` No "No release, pull request, CI run or advisory is linked for the maintenance period."

  describe "the conditions on security claims, a wallet flow and a payment in tiers" $
    it "hold for criteria that name one, and not for criteria on something else" $ do
      holds CondSecurityClaims ["The bridge is secure against replay attacks."] `shouldBe` True
      holds CondSecurityClaims ["Internal audit of the bridge."] `shouldBe` True
      holds CondSecurityClaims ["The dashboard shows each party's holdings."] `shouldBe` False
      holds CondCriteriaNameWallet ["The dApp connects a CIP-0103 wallet and signs transfers."] `shouldBe` True
      holds CondCriteriaNameWallet ["The indexer serves ledger events over a REST API."] `shouldBe` False
      holds CondTieredPayment ["Adoption: paid per validator onboarded, up to 20 validators."] `shouldBe` True
      holds CondTieredPayment ["The milestone is paid in one payment of 100,000 CC."] `shouldBe` False

  describe "the condition that the report says the scope changed" $ do
    it "holds for deferred work, also after a negation in an earlier clause or cell, and for a part of the milestone's work out of scope" $ do
      let clauses = ["Criterion A3 is deferred to Milestone 3.", "The export was not ready so D2 is postponed.", "There is no export yet because D2 is descoped.", "D2 was not ready and is deprioritized.", "D2 was not dropped but moved to Milestone 3.", "No item (D1 to D4) was dropped but D5 moved to M3 (as agreed).", "No item was dropped (see below\nD2 is deferred (as agreed).", "D2 is not ready, deferred to M3 or later.", "D2 (not ready) is deferred to Milestone 3.", "| D2 | not ready | deferred to Milestone 3 |", "D2 is not ready (deferred to Milestone 3)."]
          ends = ["D2 is not ready" <> end <> "deferred to Milestone 3." | end <- [". It is ", "! It is ", "? It is ", "; it is ", ": it is ", ", ", " - ", " – ", "—"]]
          leftOut = [work <> " is out of scope." | work <- ["D4", "A12", "The export deliverable", "The last criterion", "One of the criteria", "One item"]]
          changed = ["The export is left out by the " <> change <> "." | change <- ["scope change", "scope adjustment", "scope flexibility", "amendment", "amended scope"]]
      filter (not . saysChanged) (clauses <> ends <> leftOut <> changed) `shouldBe` []

    it "does not hold for a change word after a negation, for findings that were deferred, or for a limit that is out of scope" $
      filter saysChanged ["D2 was not deferred.", "No items were deferred or descoped.", "Nothing was changed, deferred, descoped or postponed.", "No deliverable was changed, de-prioritized, or deferred.", "None of the deliverables (D1 to D5) was deferred.", "No item of v1.2 was deferred.", "Neither deliverable was deferred.", "D2 wasn't deferred", "Two review findings were deferred to the next release.", "The last finding was postponed.", "Two review findings (both deferred) are listed.", "D2 covers the Ledger API v2; v1 is out of scope.", "ACS cleanup is out of scope for this milestone."]
        `shouldBe` []

  describe "the signal that the report links the amendment to the proposal" $ do
    let amended = reviewOf [] ("A3 is deferred to Milestone 3, as amended in " <> pullAddress 31) []
        issueWith body = unamended{contextIssue = (contextIssue unamended){issueRefBody = body}}
        unamended = reviewOf [] "A3 is deferred to Milestone 3. The work so far is in https://github.com/acme/sdk/pull/7." []
        under proposal review = review{contextSpec = (contextSpec review){M.specProposal = proposal}}
        approved = Just openProposal{M.proposalMergedAt = Just (posixSecondsToUTCTime 0)}
        -- the answer when the link check found these amendments so
        answer review found = signal SignalAmendment (factsOf review [(check mempty "MS-EVIDENCE" status (pullAddress 31) ""){checkCode = code} | (status, code) <- found])
        merged = (Pass, Nothing)
        mergedLate = (Pass, Just MergedAfterReport)
        notMerged = (Unverified, Nothing)
        calledClosed = (Pass, Just ClosedUnmerged)
    it "takes one that was merged, also beside one that the report says was closed" $
      map (answer (under approved amended)) [[merged], [mergedLate], [merged, calledClosed]] `shouldBe` replicate 3 (Yes "the merged amendment")
    it "says that the criteria are those of the approved proposal where the review did not find one merged, and nothing of them where it read no approved proposal" $ do
      map (answer (under approved amended)) [[notMerged], [calledClosed], [merged, notMerged]]
        `shouldBe` replicate 3 (No "The report links an amendment that the review did not find merged, so the criteria here are those of the approved proposal.")
      [answer (under proposal amended) [notMerged] | proposal <- [Nothing, Just openProposal]]
        `shouldBe` replicate 2 (No "The report links an amendment that the review did not find merged.")
    it "cannot tell for a pull request of the Fund that no check looked up, in the report, a later comment or the issue" $
      [answer review [] | review <- [amended, amended{contextDelivery = [], contextLater = contextDelivery amended}, issueWith (pullAddress 31)]]
        `shouldBe` replicate 3 CannotTell
    it "finds none in the proposal's own pull request, one into the delivered code or one that an HTML comment hides" $
      [answer review [] | review <- [under (Just openProposal) (issueWith (pullAddress 12)), unamended, issueWith ("<!-- " <> pullAddress 31 <> " -->")]]
        `shouldBe` replicate 3 (No "The report says the scope changed, but links no amendment to the proposal.")

  describe "the condition that the criteria promise a version" $ do
    it "holds for a version named before or after the word for publishing it, or before a registry" $
      filter (not . promisesVersion) ["Release v2.0.0 of the SDK on npm.", "`@acme/sdk` v1.0 published to npm", "Under the MIT licence, version 1.0 of the SDK is published on npm.", "v1.0 of the SDK is available from crates.io.", "The image, v1.2 on a public container registry."]
        `shouldBe` []

    it "does not hold for a version of the platform, and holds for the delivery's own beside it" $ do
      filter promisesVersion ["Publish the SDK to npm with support for Canton 3.4.", "Release the bindings for Daml SDK 3.4.9, Daml-LF 2.1, Splice 0.5.1 and protocol version 34.", "Publish the DARs built with dpm 3.4.9 for LF 2.1.", "Publish the SDK for Canton version 3.4."]
        `shouldBe` []
      promisesVersion "Publish v2.0 of the SDK for Canton 3.4." `shouldBe` True

    it "does not hold for the version of a tool or a standard or for a line of versions, and holds for the delivery's own" $ do
      filter promisesVersion ["Publish the SDK to npm, tested on Node 22.14", "Publish the SDK to npm for Node >= 22.14", "Publish the DARs built with dpm ≥ 3.4.9", "Publish the OpenAPI 3.1 specification", "passes against every Canton release live at M3 acceptance - 3.4.x today"]
        `shouldBe` []
      filter (not . promisesVersion) ["Release tagged v0.2.0 with a CHANGELOG entry", "Release 1.0 of the CLI", "The .NET SDK is published to NuGet, version 1.0.0", "Publish the SDK to npm v1.0.0"]
        `shouldBe` []

    it "holds for a package whose name ends in the platform's, and for one named with its version" $
      filter (not . promisesVersion) ["Release acme-daml v1.0 to npm.", "Deliver `acme-core@1.2.3` with tests.", "Deliver `@acme/core@1.2.3` with tests."] `shouldBe` []

    it "holds when only one of the criteria names a package with its version" $
      holds CondCriteriaPromiseVersion ["Deliver the docs.", "Deliver `acme-core@1.2.3` with tests."] `shouldBe` True

    it "holds for a package whose registry page a criterion gives, and not for one that it only links its words to" $ do
      promisesVersion "The flow ships on https://www.npmjs.com/package/@beta/wallet-gateway." `shouldBe` True
      promisesVersion "The flow ships on [`wallet-gateway`](https://www.npmjs.com/package/@beta/wallet-gateway)." `shouldBe` False

    it "does not hold for a licence's version or for a package only the report names" $ do
      filter promisesVersion ["All code is released under the Apache 2.0 licence.", "It is released under the Apache License, Version 2.0.", "It is released under the Apache Software License 2.0.", "It is released under the Business Source License 1.1.", "It is released under AGPL-3.0-or-later.", "It is released under the GNU General Public License v3.0.", "It is released under the Eclipse Public License - v 2.0.", "The docs are released under CC BY-SA 4.0.", "The docs are released under CC BY SA 4.0."]
        `shouldBe` []
      condition CondCriteriaPromiseVersion (factsOf (reviewOf ["Deliver the SDK with tests."] "The crate `acme-core@1.2.3` is on crates.io." []) [])
        `shouldBe` False

  describe "the signal that the report gives the public URL of the deployment" $ do
    it "finds a link its line calls live, whichever words of the criteria made the milestone a deployed one" $
      deploymentUrl "One working example dApp." "The dApp is live at https://demo.acme.org"
        `shouldBe` Yes "the deployment at https://demo.acme.org"

    it "takes no video, docs, guide or code host for the deployment" $
      filter (isYes . deploymentUrl "The dApp is deployed.") ["Demo video: https://youtu.be/abc123", "Live demo: https://www.youtube.com/live/abc123", "Demo: https://youtube.com/shorts/abc123", "Live docs: https://acme.github.io/sdk", "Live docs: https://acme.mintlify.app", "[Demo notes](https://docs.google.com/document/d/1)", "Live demo: [quick start](https://acme.io/start)", "Live: [the packages' READMEs](https://acme.io/packages)", "Live: [the portal](https://acme.io/docs)", "Deployed code: https://github.com/acme/dapp", "Deployed code: https://gitlab.com/acme/dapp"]
        `shouldBe` []

    it "takes no registry, no site of the Fund or the network, no relative link and no link its line does not call live" $
      filter (isYes . deploymentUrl "The dApp is deployed.") ["Demo package: https://www.npmjs.com/package/@acme/sdk", "Live packages: https://www.nuget.org/profiles/acme", "Demo package: https://central.sonatype.com/artifact/com.acme/sdk", "Live apps: https://canton.foundation/featured-apps", "Live: https://explorer.canton.network/tx", "Live: https://sync.global/apps", "Live demo: [steps](docs/demo.md)", "The dApp: https://app.acme.org"]
        `shouldBe` []

    it "takes no address of one machine or a private network for the public URL, and a public one in any letter case or in code marks" $ do
      filter (isYes . deploymentUrl "The dApp is deployed.") ["Demo: http://127.0.0.1:3000", "Live demo at http://localhost:3000", "Live on LocalNet: http://wallet.localhost:2000", "Hosted at http://0.0.0.0:8080", "Deployed at [the node](http://[::1]:3000)", "Demo: http://demo.local", "Demo: http://10.0.0.5:3000", "Demo: http://172.16.0.4", "Demo: http://192.168.1.20", "Demo: http://169.254.10.1", "Demo: http://100.64.0.7:3000"]
        `shouldBe` []
      filter (not . isYes . deploymentUrl "The dApp is deployed.") ["Demo: http://172.32.0.4", "Demo: https://demo.local.acme.org", "[Live demo](HTTPS://app.acme.org)", "The dApp is live at `https://app.acme.org`.", "The dApp is delivered.\n\nIt is live at `https://app.acme.org`."]
        `shouldBe` []

    it "asks no URL of a milestone whose criteria put it on LocalNet alone" $
      filter ((/= CannotTell) . (`deploymentUrl` "")) ["The dashboard is deployed on LocalNet.", "The dashboard is deployed on a Canton Local Net."]
        `shouldBe` []

    it "finds the deployment a report links where the criteria also name LocalNet" $
      deploymentUrl "Deploy the explorer to DevNet; run its tests on LocalNet." "Live on DevNet: https://explorer.acme.io"
        `shouldBe` Yes "the deployment at https://explorer.acme.io"

    it "finds the link that a report calls its public deployment, with the network named or without it" $
      map (deploymentUrl "Public testnet deployment operated by the team") ["Public testnet deployment: https://dex.acme.io", "Our public TestNet instance is at https://dex.acme.io", "Public deployment: https://dex.acme.io"]
        `shouldBe` replicate 3 (Yes "the deployment at https://dex.acme.io")

    it "finds the link of what is up, running, available or online on a shared network or at an address, and none of a PDF, of a tool that is available on npm or runs on Node, or of what runs at a speed" $ do
      filter ((/= Yes "the deployment at https://dex.acme.io") . deploymentUrl "The DEX is deployed.") ["The DEX is up on DevNet: https://dex.acme.io", "The two DEXes are now up and running on TestNet: https://dex.acme.io", "The DEX is running on the Canton MainNet: https://dex.acme.io", "The DEX is available at https://dex.acme.io", "The DEX is available at the following URL: https://dex.acme.io", "The DEX is available at [dex.acme.io](https://dex.acme.io)", "The DEX is online on https://dex.acme.io"]
        `shouldBe` []
      filter (isYes . deploymentUrl "The DEX is deployed.") ["The CLI is available on npm: https://acme.io/cli", "The SDK is running on Node 22: https://acme.io/sdk", "The code is available at https://github.com/acme/dex", "The script to set up on DevNet: https://acme.io/start.sh", "The audit report is available at https://acme.io/audit.pdf", "The indexer is running at 200 transactions per second: https://acme.io/load-test"]
        `shouldBe` []

    it "reads the line as a reader sees it, where the network is in bold or a link's label" $
      filter ((/= Yes "the deployment at https://dex.acme.io") . deploymentUrl "The DEX is deployed.") ["The DEX is up on [DevNet](https://dex.acme.io)", "The DEX is [up on DevNet](https://dex.acme.io)", "- The DEX is up and running on **TestNet**: https://dex.acme.io"]
        `shouldBe` []

    it "asks the URL of a milestone that is deployed or live, also where its tests run on LocalNet" $
      filter ((/= No "No public URL of the deployment is given.") . (`deploymentUrl` "")) ["The explorer is deployed to TestNet; its tests run on LocalNet.", "The explorer is deployed.", "The explorer goes live.", "Public testnet deployment operated by the team"]
        `shouldBe` []

    it "asks no URL of an SDK whose criteria name a dApp only in passing, and asks it of one deployed to TestNet" $ do
      deploymentUrl "A Go SDK, aligned upstream with wallet and dApp interoperability." ""
        `shouldBe` CannotTell
      deploymentUrl "A Go SDK, with a demo dApp deployed to TestNet." ""
        `shouldBe` No "No public URL of the deployment is given."

  describe "the condition that the criteria say the delivery is live" $ do
    it "does not hold for code on a code host or a registry, with an adjective before it or none, and holds for a deployment" $ do
      filter saysLive ["Source code hosted on a public GitHub repository.", "Source code hosted on its own GitHub repository.", "A publicly available npm package.", "The SDK is publicly available as an npm package.", "The image is hosted on an OCI registry.", "The packages are publicly available on public registries."]
        `shouldBe` []
      filter (not . saysLive) ["The explorer is deployed to DevNet.", "The explorer is deployed to LocalNet and DevNet.", "The explorer is deployed to Local Net and DevNet.", "The explorer is deployed to LocalNet and Canton DevNet.", "The explorer is deployed to LocalNet/DevNet.", "The explorer is hosted at https://explorer.acme.io.", "The explorer is publicly available.", "The explorer is publicly available on MainNet."]
        `shouldBe` []

    it "does not hold for source code or a library made public, for code opened under a licence, for LocalNet, a local cluster, a sandbox or Docker alone, or for a party hosted on a participant" $
      filter saysLive ["The models are publicly available as source code.", "A publicly available library.", "The SDK is publicly available under the MIT licence.", "The SDK is publicly available as open source.", "The explorer is publicly available on LocalNet.", "The explorer is deployed to a Canton Local Net.", "The explorer is deployed to a local cluster.", "The explorer is deployed on a sandbox.", "The explorer is deployed to a Canton sandbox.", "The service is hosted on Docker.", "The party is hosted on two participants."]
        `shouldBe` []

    it "does not hold for other teams' use in production" $ do
      filter saysLive ["At least 5 Featured Apps use the SDK in production on MainNet.", "At least 3 Featured Apps in production on MainNet."] `shouldBe` []
      saysLive "The indexer runs in production on MainNet." `shouldBe` True

    it "does not hold for docs, a video, a workshop, an image, a release or a repository, and holds for a service, alone or beside them" $ do
      filter saysLive ["Documentation site is live", "Docs hosted at docs.acme.example", "The API docs are live", "Tutorial videos hosted on YouTube", "The demo video is hosted on YouTube", "Two workshops hosted on Zoom", "Publicly accessible docker image and helm chart", "every Canton release live at M3 acceptance", "The repository is publicly available", "The dashboard gets filters; its docs are live"]
        `shouldBe` []
      filter (not . saysLive) ["The dashboard is live", "The explorer is hosted at explorer.acme.example", "Deployed to TestNet", "The dashboard and its docs are live", "The product is deployed at acme.example with its docs", "Open-source release and a reference instance live on MainNet", "The first release, and its public deployment", "The first release, and its public TestNet deployment", "The indexer is live on MainNet; its docs are published", "The indexer is live on MainNet. Its docs are published."]
        `shouldBe` []

    it "does not hold for code used in production, ready for it or tried in production-like scenarios" $
      filter saysLive ["The SDK is ready for use in production", "a .dar that is used in production", "in production-like scenarios", "Tested in production conditions"]
        `shouldBe` []

  describe "the condition that the criteria name a network, an end-to-end flow or an on-ledger step for the delivery's own steps" $ do
    it "does not hold for a network named only where other teams use the work" $ do
      filter namesNetwork ["At least 5 Featured Apps use the SDK in production on MainNet.", "At least 3 Featured Apps in production on MainNet.", "Three teams already use the SDK in production on MainNet.", "Three apps/teams run the SDK on MainNet.", "Other teams run the SDK on MainNet."]
        `shouldBe` []
      filter (not . namesNetwork) ["The flow runs on a Canton Local Net.", "Deploy 2 validators on TestNet running the bridge.", "Two sample dApps run on DevNet.", "The dashboard and other apps run on MainNet.", "Three teams use the SDK, and the bridge settles transfers on DevNet.", "Three teams use the SDK and the bridge is live on DevNet.", "Three teams use the SDK on MainNet. The bridge runs on DevNet.", "The indexer is used in production by our own dashboard on MainNet."]
        `shouldBe` []
      holds CondCriteriaNameNetwork ["At least 5 Featured Apps use the SDK.", "The bridge settles a transfer on DevNet."] `shouldBe` True

    it "does not hold for a network named only to say where the work is adopted" $
      filter namesNetwork ["The SDK is adopted by partner teams on MainNet.", "The SDK is used by at least three teams on MainNet.", "The SDK is used by external teams on MainNet.", "The SDK is used in production by partners on MainNet.", "The SDK is used in production on MainNet by partners.", "Adopters confirm the flow on TestNet.", "MainNet adoption by partners.", "Two MainNet adoptions.", "Usage on Canton MainNet is reported monthly.", "At least four production adoptions on Canton MainNet."]
        `shouldBe` []

    it "holds for work on a network or in a sandbox, and not for one that is only named, nor for the Ledger API" $ do
      filter (not . namesNetwork) ["Integration tests pass on LocalNet", "TestNet deployment", "The bridge settles on Canton DevNet", "The rewards are live on the Global Synchronizer MainNet", "Integration tests against a local cn-quickstart deployment", "Tests in a sandbox", "Daml script and sandbox integration tests for both slices", "Integration testing on staging environments (DevNet, TestNet)", "Regression tests and MainNet validation", "Upgrade MainNet to a new version of Canton", "Tests pass on a fresh Splice LocalNet", "It runs the code, including LocalNet and browser steps", "2 validators run the bridge on TestNet"]
        `shouldBe` []
      filter namesNetwork ["Localnet initial release", "Security audit completed before MainNet launch", "Load tested on three machines before MainNet launch", "Agents run in a sandboxed browser", "Active set fetcher design against JSON Ledger API", "The Ledger API was independently reviewed in 2025"]
        `shouldBe` []

    it "holds for a flow of the delivery's own run end to end, and not for examples, other end-to-end work or what other teams run" $ do
      filter (not . namesNetwork) ["An end-to-end transfer between two parties", "End-to-end demonstration of both flows", "The payment flow is tested end-to-end", "At least one end-to-end OTC / RFQ settlement flow"] `shouldBe` []
      filter namesNetwork ["Add at least 2 end-to-end reference examples using generated types.", "5-10 developers complete the modules end-to-end", "End-to-end encryption", "At least 3 partner teams run the e2e examples.", "End-to-end " <> T.replicate 5_000 "-"] `shouldBe` []

    it "holds for a step on the ledger of the delivery's own, and not for a verb alone" $ do
      namesNetwork "Demonstrate codegen -> submit command -> observe transaction -> query ACS on both gRPC and JSON paths." `shouldBe` True
      namesNetwork "Submit a command and read back the transaction" `shouldBe` True
      namesNetwork "Initial SDK surface for create/query/withdraw/cancel." `shouldBe` False

  describe "onlyOnSharedNetworks" $
    it "holds where the delivery's own steps are on DevNet, TestNet or MainNet, and not where one is on LocalNet, CN Quickstart or a sandbox or none names a network" $ do
      let shared criteria = onlyOnSharedNetworks (factsOf (reviewOf criteria "" []) [])
      filter (not . shared) [["TestNet deployment"], ["An end-to-end transfer between two parties", "The bridge settles on Canton MainNet"], ["The flow runs on DevNet in a sandboxed browser"]]
        `shouldBe` []
      filter shared [["The flow runs on LocalNet and DevNet"], ["TestNet deployment", "Tests in a sandbox"], ["TestNet deployment", "Tests against a cn-quickstart deployment"], ["An end-to-end transfer between two parties", "Security audit completed before MainNet launch"], ["An end-to-end transfer between two parties", "Other teams run the SDK on MainNet."]]
        `shouldBe` []

  describe "the signal that the steps that need a node ran" $ do
    it "takes no CI run whose paragraph says nothing of the node" $
      nodeSteps "Bring up LocalNet, then run `cargo test --test live`.\n\nThe unit tests need no node: https://github.com/acme/streams/actions/runs/90612"
        `shouldBe` No "The report names the network and a command (cargo test), but no log, CI run or update IDs show that steps that need a node ran."

    it "takes a CI run that its own words, its heading or a later comment's own words tie to the node, and no other" $ do
      let run = "https://github.com/acme/kit/actions/runs/7"
          followed report later = signal SignalNodeSteps (factsOf (reviewOf [] report []){contextLater = [commentOf 2 later]} [])
      filter ((/= Yes "a CI run for the steps that need a node") . nodeSteps) ["The live suite: " <> run, "The e2e tests: " <> run, "## LocalNet\n\nAll green: " <> run, "## Local Net\n\nAll green: " <> run]
        `shouldBe` []
      filter (isYes . nodeSteps) ["## LocalNet\n\nBring it up.\n\n## Unit tests\n\nAll green: " <> run, "- LocalNet: `make e2e`\n- Unit tests: " <> run, "> The live suite: " <> run, "All green: https://github.com/acme/localnet-kit/actions/runs/7", "All green: Https://github.com/acme/localnet-kit/actions/runs/7", "Bring up LocalNet.\n## Unit tests\nAll green: " <> run, "Bring up LocalNet:\n```\nmake up\n```\nUnit tests: " <> run]
        `shouldBe` []
      followed "The SDK is delivered." ("The live suite: " <> run) `shouldBe` Yes "a CI run for the steps that need a node"
      filter (/= noNodeCommand) [followed ("All green: " <> run) "It ran on LocalNet.", followed "## LocalNet" ("All green: " <> run)] `shouldBe` []

    it "takes a pasted run only where its block, its heading or the paragraph before it names the node" $ do
      filter ((/= Yes "a log for the steps that need a node") . nodeSteps) ["The live suite against LocalNet:\n\n```\ntest result: ok. 12 passed; 0 failed\n```", "The output:\n\n```\n$ kit --network localnet\n12 passed\n```", "## LocalNet\n\n```\n12 passed\n```", "The live suite against LocalNet:\n\n```\n$ kit start\n```\n\n```\n12 passed\n```", "## LocalNet\n\n```\nok  \tgithub.com/acme/sdk\t0.012s\n```"]
        `shouldBe` []
      filter (isYes . nodeSteps) ["The unit tests:\n\n```\ntest result: ok. 12 passed; 0 failed\n```\n\nBring up LocalNet, then run `cargo test --test live`.", "Bring up LocalNet.\n\n## Unit tests\n\n```\n12 passed\n```", "Bring up LocalNet.\n\n## Unit tests\n\n```\nok  \tgithub.com/acme/sdk\t0.012s\n```", "From https://github.com/acme/localnet-kit:\n\n```\n12 passed\n```"]
        `shouldBe` []

    it "takes a count of passed tests for a log only in code" $ do
      filter ((/= noNodeCommand) . nodeSteps) ["On LocalNet, 42 passed.", "- Suites:\n    - On LocalNet, 42 passed."]
        `shouldBe` []
      nodeSteps "On LocalNet, `42 passed`." `shouldBe` Yes "a log for the steps that need a node"

    it "quotes the command of the steps that need a node rather than one of the tests that need none" $
      nodeSteps "The unit tests need no node: `npm test`.\n\nBring up LocalNet, then run `cargo test --test live`."
        `shouldBe` No "The report names the network and a command (cargo test), but no log, CI run or update IDs show that steps that need a node ran."

    it "says that no build or test command is given where the report names a network and none, or only a command of the delivery's own tool" $
      filter ((/= noNodeCommand) . nodeSteps) ["The release brings up a LocalNet.", "Run `dpm localnet token create` on the LocalNet."]
        `shouldBe` []

    it "ties a table row to the node by its own words, not by another row's" $
      nodeSteps "| Part | Evidence |\n| --- | --- |\n| Validator count | `localnet.yaml` |\n| Smoke test | `cargo test --test smoke`, https://github.com/acme/kit/actions/runs/7 |"
        `shouldBe` No "No log, CI run or update IDs show that steps that need a node ran."

    it "says the report names the network and a command only where a command stands in a part tied to the node, and cannot tell where one of them may stand in an unread README" $ do
      nodeSteps "Featured Apps run the SDK on MainNet.\n\nTo upgrade the bindings, run `cargo test`, as in the README."
        `shouldBe` No "No log, CI run or update IDs show that steps that need a node ran."
      nodeSteps "Bring up LocalNet, then run `make e2e`, as in the README."
        `shouldBe` No "The report names the network and a command (make e2e), but no log, CI run or update IDs show that steps that need a node ran."
      nodeSteps "The live suite: `cargo test --test live`."
        `shouldBe` No "No network, steps, log or update IDs are given for the steps that need a node."
      map nodeSteps ["LocalNet is set up as in the README.", "The README runs `cargo test`."]
        `shouldBe` replicate 2 (Unclear "The review did not read the README that the report names, which may give the steps that need a node.")
      signal SignalNodeSteps (factsOf (reviewOf [] "LocalNet is set up as in the README." []) []){factsReadmes = Map.singleton "acme/sdk" "Run `make e2e`."}
        `shouldBe` noNodeCommand

    it "takes a deployment that a DevNet line links" $
      nodeSteps "Bring up LocalNet, then run `cargo test --test live`.\n\n[streams.acme.org](https://streams.acme.org) - Live on DevNet"
        `shouldBe` Yes "the deployment on the network"

    it "takes no docs site for proof that the steps ran, and no deployment whose line names no network" $
      filter (isYes . nodeSteps) ["The steps are on the docs site: https://acme.github.io/streams", "Live demo: https://streams.acme.org"]
        `shouldBe` []

  describe "the signal that the report gives one docs entry point" $ do
    it "finds a site's docs page, a Mintlify site, a docs folder of a delivered repository or its index page" $
      map (docsEntry []) ["API docs: https://app.acme.io/docs", "Docs: https://acme.io/docs-v2/start", "Guides: https://github.com/acme/sdk/tree/main/docs/dev", "Start at `docs/README.md`.", "Start at ./docs/README.md.", "Docs: https://acme.mintlify.app"]
        `shouldSatisfy` all isYes

    it "finds a docs site by its host, and the docs folder or its index page by each of their addresses" $ do
      map (docsEntry []) ["https://docs.acme.io/start", "https://acme.github.io/sdk", "https://acme.gitbook.io/sdk", "http://acme.readthedocs.io", "http://acme.io/docs", "https://acme.io/documentation"]
        `shouldSatisfy` all isYes
      map (docsEntry []) ["https://github.com/acme/sdk/tree/main/docs/", "https://github.com/acme/sdk/blob/main/docs", "github.com/acme/sdk/tree/main/docs"]
        `shouldSatisfy` all isYes
      [docsEntry [] (folder <> page) | folder <- ["https://github.com/acme/sdk/blob/main/docs/", "docs/"], page <- ["README.md", "index.md", "SUMMARY.md"]]
        `shouldSatisfy` all isYes

    it "takes a docs folder whose address a full stop, a comma or a bracket ends" $
      map (docsEntry []) ["The docs are in https://github.com/acme/sdk/tree/main/docs.", "See https://github.com/acme/sdk/tree/main/docs, with the guides.", "Docs: <https://github.com/acme/sdk/tree/main/docs>"]
        `shouldSatisfy` all isYes

    it "takes a folder deeper in the docs folder, and neither docs-old, old-docs or docsite nor a path from ../" $ do
      docsEntry [] "Guides: https://github.com/acme/sdk/tree/main/docs/dev/api/" `shouldBe` Yes "the docs entry point (https://github.com/acme/sdk/tree/main/docs/dev/api/)"
      map (docsEntry []) ["https://github.com/acme/sdk/tree/main/docs-old", "https://github.com/acme/sdk/tree/main/docs.old", "See old-docs/README.md.", "https://acme.io/docsite", "See ../docs/README.md."]
        `shouldSatisfy` all (== No "No docs URL or index page is given.")

    it "finds a portal by a first path segment that ends in docs" $
      docsEntry [] "API documentation portal: [`/api-docs`](https://acme.io/api-docs)." `shouldBe` Yes "the docs entry point (https://acme.io/api-docs)"

    it "takes the docs folder by an address with www, and its index page by a path from the root of the repository" $ do
      docsEntry [] "Docs: https://www.github.com/acme/sdk/tree/main/docs"
        `shouldBe` Yes "the docs entry point (https://www.github.com/acme/sdk/tree/main/docs)"
      docsEntry [] "Start at `/docs/README.md`." `shouldBe` Yes "the docs entry point (/docs/README.md)"

    it "takes no owner on GitHub or GitLab whose name ends in docs for a site's docs page, with www or without, or in a raw file's address" $ do
      docsEntry [] "The code: https://github.com/acme-docs/sdk" `shouldBe` No "No docs URL or index page is given."
      docsEntry [] "The code: https://gitlab.com/acme-docs/sdk" `shouldBe` No "No docs URL or index page is given."
      docsEntry [] "The code: https://www.github.com/acme-docs/sdk" `shouldBe` No "No docs URL or index page is given."
      docsEntry [] "Its README: https://raw.githubusercontent.com/acme-docs/sdk/main/README.md" `shouldBe` No "No docs URL or index page is given."

    it "takes no file of the docs folder for the entry point, by a tree link either" $
      docsEntry [] "Guide: https://github.com/acme/sdk/tree/main/docs/guide.md"
        `shouldBe` No "No docs URL or index page is given."

    it "takes the docs of no other project's repository, and no docs page of the network's own sites" $ do
      docsEntry [] "The design follows https://github.com/other/spec/tree/main/docs"
        `shouldBe` No "No docs URL or index page is given."
      docsEntry [] "Its index is https://github.com/other/spec/blob/main/docs/README.md"
        `shouldBe` No "No docs URL or index page is given."
      docsEntry [] "See https://canton.network/docs/intro and https://docs.digitalasset.com/build/3.4/index.html"
        `shouldBe` No "No docs URL or index page is given."
      docsEntry [] "See https://canton.foundation/docs, https://docs.sync.global and http://Docs.Daml.com/app-dev"
        `shouldBe` No "No docs URL or index page is given."

    it "takes no repository's docs folder when no delivered repository is known" $
      signal SignalDocsEntry (factsOf (reviewOf [] "Guides: https://github.com/acme/sdk/tree/main/docs/dev" []) [])
        `shouldBe` No "No docs URL or index page is given."

    it "gives the hosted docs of the delivery, not the network's named before them or the folder in the repository" $
      docsEntry ["A README documents each flow."] "Built on https://docs.digitalasset.com. The docs are in https://github.com/acme/sdk/tree/main/docs and at https://docs.acme.io."
        `shouldBe` Yes "the docs entry point (https://docs.acme.io)"

    it "takes a delivered repository's docs folder whatever the case of its name" $
      docsEntry [] "Guides: https://github.com/Acme/SDK/tree/main/docs/dev"
        `shouldBe` Yes "the docs entry point (https://github.com/Acme/SDK/tree/main/docs/dev)"

    it "takes a delivered repository's docs folder only where the criteria place the docs in the repository or a README" $ do
      docsEntry ["Documentation and guides for integrators."] "Developer docs: https://github.com/acme/sdk/tree/main/docs/dev"
        `shouldBe` No "The report links docs only in the repository (https://github.com/acme/sdk/tree/main/docs/dev), not hosted docs."
      docsEntry ["A README documents each flow."] "Developer docs: https://github.com/acme/sdk/tree/main/docs/dev"
        `shouldBe` Yes "the docs entry point (https://github.com/acme/sdk/tree/main/docs/dev)"
      docsEntry ["Documentation in the packages' READMEs."] "Developer docs: https://github.com/acme/sdk/tree/main/docs/dev"
        `shouldBe` Yes "the docs entry point (https://github.com/acme/sdk/tree/main/docs/dev)"

    it "reads where the docs go from each criterion that names docs, and from no other" $ do
      map (`docsEntry` "Start at `docs/README.md`.") [["Documentation for integrators."], ["Docs for integrators."], ["A tutorial for integrators."], ["A README documents each flow.", "Guides for integrators."]]
        `shouldSatisfy` all (== No "The report links docs only in the repository (docs/README.md), not hosted docs.")
      map (`docsEntry` "Start at `docs/README.md`.") [["Documentation in the repository."], ["Docs in both repositories."], ["Docs in both repos."], ["Docs in each repo."], ["A README documents each flow.", "Tests pass in CI."]]
        `shouldSatisfy` all isYes

    it "takes no Google document for the docs entry point" $
      docsEntry [] "Design notes: https://docs.google.com/document/d/abc123" `shouldBe` No "No docs URL or index page is given."

    it "takes no single page of another project's docs folder for the entry point" $
      docsEntry [] "The design follows https://github.com/other/spec/blob/main/docs/guide.md."
        `shouldBe` No "No docs URL or index page is given."

  describe "the signal that each usage number has a source" $ do
    it "reads counts of users, accounts, Canton parties and transactions as usage numbers, in bold, in code or after a label too, and no amount of Canton Coin, count of teams or user guides, or unlabelled count in a sentence of under twenty characters" $ do
      filter ((== CannotTell) . usage) ["The explorer has **1,200** active users.", "The wallet holds 3k+ funded accounts.", "The wallet created 340 different Canton parties.", "The bridge settled `1.2 million` transactions.", "It has 50 new users.", "**Registered users:** 20,000", "User count: 20,000"]
        `shouldBe` []
      filter ((/= CannotTell) . usage) ["We claim 50,000 CC for this milestone.", "Nearly 20 applicant teams planned to build on the SDK.", "The docs hold 3 user guides.", "It has 5 new users."]
        `shouldBe` []

    it "takes a link, a party ID or an update ID on the number's line for its source, also beside a video, but no video alone" $ do
      filter ((/= Yes "a source next to each usage number found") . usage) ["The dashboard counts 1,200 active users: https://acme.io/stats", "The wallet created 340 Canton parties, among them " <> partyOf "acme" <> ".", "The bridge settled 12,000 transactions, the last in update 1220" <> T.replicate 64 "b" <> ".", "Talk: https://youtu.be/abc123. The explorer has 1,200 active users: https://acme.io/stats", "The explorer has 1,200 active users. See https://acme.io/stats."]
        `shouldBe` []
      usage "Talk: https://youtu.be/abc123. The explorer has 1,200 active users."
        `shouldBe` No "No source is given for 1 sentence with a usage number, for example: The explorer has 1,200 active users."

    it "counts the sentences whose line has no source and quotes the first without its Markdown or a colon at its end, cut at 120 characters" $ do
      usage "The explorer has 1,200 active users: https://acme.io/stats\n- The bridge settled 12,000 transactions.\n- The wallet holds 3,400 funded accounts."
        `shouldBe` No "No source is given for 2 sentences with a usage number, for example: The bridge settled 12,000 transactions."
      usage "At least 1,200 users signed up in the first week:"
        `shouldBe` No "No source is given for 1 sentence with a usage number, for example: At least 1,200 users signed up in the first week"
      usage ("The explorer has 1,200 users " <> T.replicate 200 "x")
        `shouldBe` No ("No source is given for 1 sentence with a usage number, for example: The explorer has 1,200 users " <> T.replicate 90 "x" <> "…")

  describe "the signal that the report names the adopters" $ do
    it "credits adopters in a labelled list, or a linked name that uses the work" $
      filter ((/= Yes "the adopters, with links") . adopters []) ["Teams using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)", "[Acme Pay](https://acme.io) uses the SDK.", "[Acme Pay](https://acme.io) is now running the SDK.", "[Acme Pay](https://acme.io), Featured App, runs the SDK.", "[Acme Pay](docs/acme-pay.md) uses the SDK: https://acme.io", "Featured Apps, by name: https://acme.io", "By name, adopters: https://acme.io", "The list (Featured Apps): https://acme.io", "[Acme Pay](https://acme.io) and [Beta Wallet](https://beta.example) integrate the SDK."]
        `shouldBe` []

    it "reads the label in bold marks, after a bullet or in a cell, and the address in brackets or with a capital letter" $
      filter (not . isYes . adopters []) ["**Teams using the SDK:** https://acme.io", "**Teams**: https://acme.io", "* Teams: https://acme.io", "+ Teams: https://acme.io", "1. Teams: https://acme.io", "| **Teams** | https://acme.io |", "Applications using the SDK: https://acme.io", "Acme Pay (https://acme.io) uses the SDK.", "Https://acme.io uses the SDK."]
        `shouldBe` []

    it "credits a linked list under a heading that names the adopters, and no list without links or under the next heading, no list above it, no table under it and none under a title or a heading that only speaks of adoption, feedback or documents" $ do
      filter ((/= Yes "the adopters, with links") . adopters []) ["## Adopters\n\n- Acme Pay\n- [Beta Wallet](https://beta.example)", "### Teams using the SDK\n\nThey wrote to us.\n\n1. Acme Pay: https://acme.io", "## Adopters and evaluators\n\n- Acme Pay: https://acme.io", "## 3. Adoption\n\n- Acme Pay: https://acme.io", "## Two teams actively evaluating the SDK\n\n- Acme Pay: https://acme.io"]
        `shouldBe` []
      filter (isYes . adopters []) ["## Adopters\n\n- Acme Pay\n- Beta Wallet", "## Adopters\n\n- Acme Pay\n\n## Code\n\n- https://github.com/acme/sdk", "- https://github.com/acme/sdk\n\n## Adopters\n\n- Acme Pay", "## Evaluators\n\n| Round | Issue |\n| --- | --- |\n| First | https://github.com/acme/sdk/issues/15 |", "# Milestone 2: Public Testnet and Builder Adoption\n\n- https://github.com/acme/sdk", "### Documented feedback from those evaluations\n\n- https://github.com/acme/sdk/issues/15", "### Documentation for integrators\n\n- https://github.com/acme/sdk/tree/main/docs", "## Guide for new adopters\n\n- https://github.com/acme/sdk/tree/main/docs", "## Example apps using the SDK\n\n- https://github.com/acme/sdk/tree/main/examples/swap"]
        `shouldBe` []

    it "credits a comment another account posted on the issue before the report, or one the report links, and cannot tell where the criteria count apps" $ do
      let comment = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-2"
          commented criteria = signal SignalAdopters (factsOf (reviewOf criteria "The SDK is used by seven teams." []){contextOthers = [(commentOf 2 "We run the SDK."){reportAuthor = "acme-pay"}]} [])
          confirmed criteria = adopters criteria ("Confirmed in " <> comment)
      commented [] `shouldBe` Yes "comments on the issue by other accounts"
      confirmed [] `shouldBe` Yes "a link to a comment on an issue"
      [answered ["At least 5 Featured Apps use the SDK."] | answered <- [commented, confirmed]]
        `shouldBe` replicate 2 (Unclear "The criteria count apps or validators, and the report does not give a party ID for each, but a comment may confirm them.")

    it "calls the adopters missing when the report links none and no other account commented before it" $
      adopters [] "The SDK is used by seven teams."
        `shouldBe` No "No line that speaks of adopters or evaluators, and none that starts a list item under a heading that names them, has a link, and nobody but the grantee and the reviewers commented on the issue before the report."

    it "asks the party IDs of the apps or validators the criteria count, and not of the teams they count" $ do
      let linking criterion = adopters [criterion] "Teams using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)"
      filter ((/= noParty) . linking) ["At least 5 Featured Apps use the SDK.", "At least 5 validators use the API.", "Three applications use the API.", "At least 7 apps/teams use the SDK.", "The API is used by at least 5 validators.", "The API is used by three partner apps.", "The SDK is adopted by 5+ teams/apps."]
        `shouldBe` []
      filter ((/= Yes "the adopters, with links") . linking) ["At least 5 teams use the SDK in their apps.", "At least one Featured App uses the SDK.", "2 validators run the bridge on TestNet.", "Load test with 50 validators using the API."] `shouldBe` []
      adopters ["At least 5 teams use the SDK."] ("It runs as " <> partyOf "acme-pay" <> " and " <> partyOf "beta-wallet") `shouldBe` Yes "party IDs"
      adopters ["At least 5 Featured Apps use the SDK."] ("Featured Apps using the SDK: [Acme Pay](https://acme.io) (" <> partyOf "acme-pay" <> "), [Beta Wallet](https://beta.example) (" <> partyOf "beta-wallet" <> "), confirmed in https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-2")
        `shouldBe` Yes "party IDs"

    it "says beside the missing party IDs whether the adopters are named with links" $ do
      let counted = adopters ["At least 5 Featured Apps use the SDK."]
      counted "Five apps use the SDK." `shouldBe` No "The criteria count apps or validators, and the report does not give a party ID for each."
      counted "Partner feedback: https://acme.io" `shouldBe` noParty

    it "takes no party ID given for a payout, and takes two on one line about payments" $ do
      let afterApp later = appsAfterLater ["The app runs as " <> partyOf "acme-pay", later]
      filter ((/= noParty) . afterApp) ["This is the party for the payout:\n\n" <> partyOf "acme", "From now on the payouts go to " <> partyOf "acme-treasury", "The payment goes to " <> partyOf "acme", "Paid to " <> partyOf "acme", "Payable to " <> partyOf "acme"]
        `shouldBe` []
      appsAfterLater ["Payments arrive at " <> partyOf "acme-pay" <> " and " <> partyOf "beta-wallet"] `shouldBe` Yes "party IDs"

    it "takes no single party ID, given once or twice, whatever words stand beside it" $ do
      appsAfterLater ["Here is the party we would like to use for this: `" <> partyOf "acme" <> "`"]
        `shouldBe` noParty
      appsAfterLater ["Here is the party we would like to use for this: `" <> partyOf "acme" <> "`", "You can use the same wallet, " <> partyOf "acme"]
        `shouldBe` noParty

    it "names no adopter by a word only listed among other things, by what users can do or by what the delivery uses" $
      filter (isYes . adopters []) ["The API serves the network surface (validators, Featured Apps, CC price): https://api.acme.io/openapi.json", "The API serves (Featured Apps, CC price): https://api.acme.io/openapi.json", "Users can now sign in at https://acme.io", "Users in the EU sign in at https://acme.io", "The client uses [tonic](https://docs.rs/tonic).", "The API serves (CC price, Featured Apps): https://api.acme.io/openapi.json", "The API serves the network surface (deployments, adopters, CC price): https://api.acme.io/openapi.json"]
        `shouldBe` []

  describe "the condition that the criteria name a pull request or an upstream repository" $
    it "holds for a pull request the work opens, merges or gets approved and for work given upstream, and not where pull requests are only named or reviewed or an upstream release is followed" $ do
      filter (not . namesPulls) ["Submit a pull request to acme/sdk", "A merged PR to acme/sdk", "Open a pull request that adds the parser", "Draft Daml PR with the core templates", "The PRs are merged", "Fixes (PRs #541 and #543 in acme/sdk)", "PR to the Splice repository with the new release steps", "Contributions to acme/sdk", "PR merged upstream", "Fixes contributed upstream", "The fix is upstreamed", "Upstream the fix to Splice", "All review comments addressed; PR approved by the maintainers"]
        `shouldBe` []
      filter namesPulls ["CI runs on push and pull request", "Open-source repository with CI on every pull request", "external PRs triaged within a reasonable SLA", "Every PR is reviewed by a second engineer", "Every PR to the repository is reviewed", "A bot that comments on pull requests", "PRs reviewed within 2 weeks", "PR validation workflows", "public issue/PR activity", "the support model of the approved grant (PR #262)", "The fork stays compatible with upstream releases", "integrated with the upstream Splice SDK", "For related work, changes must remain upstream-compatible and accompanied by tests."]
        `shouldBe` []

  describe "the condition that the milestone delivers an audit" $
    it "holds for an audit that is the delivery, and not for one that is prepared, out of scope or another milestone's, nor for an auditor or a report named for something else" $ do
      filter (not . deliversAudit) ["Independent security audit completed and report published", "Independent audit report published by M1", "Selected Independent Auditor: RFQ", "Independent security review of the client, codegen, and token crates", "The contracts are audited by a third party", "An audit by a security firm", "The audit report is published", "An independent auditor reviews the contracts. The team prepares a fix for each finding."]
        `shouldBe` []
      filter deliversAudit ["Prepare the code for an external audit", "Threat model written; an external audit follows in Milestone 4", "An external audit follows", "The external audit is delivered by M4", "An external audit in Milestone 1.2", "An external audit is planned", "The external audit comes later", "an external audit is out of scope for this milestone", "An external audit is not part of this milestone", "Regulators and auditors can be added as observers", "Use by an independent auditor", "verifies the DAR hash, publisher signature, and auditor signature", "exports an audit report of all transfers"]
        `shouldBe` []

  describe "the condition that the criteria count adopters" $ do
    it "holds for two nouns joined by a slash, and for adopters that demonstrate, evaluate, try or give feedback" $
      filter (not . countsAdopters) ["At least 7 external projects/teams demonstrate a LocalNet workflow.", "Three teams evaluate the SDK.", "Ten users try the wallet.", "Two partners give feedback on the API.", "Two partners gave feedback on the API.", "One external company uses the SDK."]
        `shouldBe` []

    it "holds for users named with others after or, and for those that are actively using the work" $
      filter (not . countsAdopters) ["Two external teams or ecosystem builders evaluate the testnet.", "Five companies or other ecosystem teams use the kit.", "Two teams actively evaluating the testnet", "5 external projects are actively using the kit."]
        `shouldBe` []

    it "holds for a count in words after used by, and for adoption by someone" $
      filter (not . countsAdopters) ["The SDK is used by three teams.", "The SDK is used by over 3 teams.", "The SDK is used in production by more than 3 teams.", "The SDK is adopted by partner teams."] `shouldBe` []

    it "does not hold where what stands after or are no users of the work" $
      filter countsAdopters ["A proposal needs two validators or one admin to confirm it.", "The screen lists 10 users or groups that have a role.", "Two validators or participants run the bridge on TestNet."]
        `shouldBe` []

    it "does not hold for the delivery's own samples and examples" $
      filter countsAdopters ["Two sample dApps demonstrate the flows.", "Deliver 2 example projects demonstrating the SDK.", "Two reference apps use the SDK.", "Two demo apps use the SDK.", "The SDK is used by two new sample apps.", "The SDK is used by two of our sample apps.", "Deliver three apps built with the SDK."]
        `shouldBe` []

    it "holds for validators that use the work, and not for the delivery's own on a network for tests or for the users of a load test" $ do
      filter (not . countsAdopters) ["At least 5 Featured Apps use the SDK.", "3 validators deploy the package on MainNet", "3 external validators run the bridge on TestNet", "At least 5 validators use the API on TestNet", "The API is used by 5 validators on TestNet", "Validator free tier active with at least 5 validators using the API", "Load tests pass; at least 5 Featured Apps use the SDK"]
        `shouldBe` []
      filter countsAdopters ["2 validators run the bridge on TestNet", "3 validators have deployed the package on DevNet", "Two validators deploy the package on DevNet", "2 validators run v1.2 of the bridge on a LocalNet", "Load test with 500 users running transfers for one hour", "Stress-tested with 500 users running transfers", "500 concurrent users run transfers for one hour"]
        `shouldBe` []

  describe "the signal that the report declares evidence given in private" $ do
    it "takes evidence given privately, by e-mail or only to the committee, under an NDA or under confidentiality, available on request or in a private repository" $ do
      let given = ["The signed contracts were shared privately with the members of the committee.", "The pilot's logs were given to the reviewers in a private channel.", "The partner list went to Tech & Ops by e-mail.", "The customer contracts were e-mailed to the committee.", "The test report was emailed to the champion.", "The code is in a public repository. Its usage logs went to the committee only."]
          byMail = ["The contracts were " <> sent <> " by e-mail." | sent <- ["sent to the grant's champion", "supplied to the Foundation", "provided to our third-party reviewers", "submitted to tech and ops", "disclosed to T&O", "forwarded to a reviewer"]]
          kept = ["The pilot's figures are " <> how <> "." | how <- ["committee-only", "for the committee only", "shared only with the committee", "given only to the committee", "under NDA", "under a mutual NDA", "under confidentiality", "under strict third-party confidentiality", "available on request", "provided upon request", "shared on request", "in a private repo", "in private repos", "in a private repository", "in private repositories"]]
      filter ((/= Yes "a note on evidence given in private") . answerTo SignalPrivateDeclared) (given <> byMail <> kept)
        `shouldBe` []

    it "takes no e-mail about a payout or a complaint, no tests an outside reviewer shared in private, and nothing submitted in the open, also with a sentence on an e-mail after it" $
      filter ((/= CannotTell) . answerTo SignalPrivateDeclared) ["I have also e-mailed the party for the payout.", "I raised this by e-mail to the Foundation and had no reply.", "The outside review's three tests, shared privately with a partner outside of the committee, pass.", "The milestone was submitted to the committee.", "The milestone was submitted to the committee. The partners were told by e-mail."]
        `shouldBe` []

  describe "the conditions on more than one criterion" $ do
    it "take no word or number that one criterion ends with for a part of the next" $ do
      let bridge = ["Support Canton 3.4", "Validators run the bridge on TestNet"]
      holds CondCriteriaCountAdopters bridge `shouldBe` False
      holds CondCriteriaNameNetwork bridge `shouldBe` True
      holds CondCriteriaSayLive ["Support Canton 3.4", "Apps run in production on MainNet"] `shouldBe` True
      holds CondCriteriaPromiseVersion ["All code is released under the Apache License", "v1.0 of the SDK is published on npm"] `shouldBe` True
      holds CondPublishesPackage ["The API docs are published", "v1.0 of the SDK has tests"] `shouldBe` False
      holds CondCriteriaSayReproducible ["Build the SDK step by step", "Docs of the API"] `shouldBe` True

    it "take an audit for the delivery unless its own criterion says the work is only prepared for one" $ do
      holds CondAuditMilestone ["Prepare the contracts for the audit", "Publish the audit report"] `shouldBe` True
      holds CondAuditMilestone ["Prepare the audit report"] `shouldBe` False

  describe "the signal that the promised package versions were published by the day of the report" $ do
    it "takes the tree of a tag, a file of a release, and a page on NuGet or Maven Central, which also says in any letter case that a package is published, but no branch's tree and no other page there" $ do
      let given = isYes . answerTo SignalPackagePublished
      ["https://github.com/acme/sdk/tree/v1.2", "https://github.com/acme/sdk/releases/download/v1.2.0/sdk.tgz", "https://www.nuget.org/packages/Acme.Sdk/1.0.0", "https://central.sonatype.com/artifact/com.acme/sdk/1.0.0", "https://repo1.maven.org/maven2/com/acme/sdk/1.0.0/", "https://repo.maven.apache.org/maven2/com/acme/sdk/1.0.0/"] `shouldSatisfy` all given
      reportsPackage "The SDK is at https://www.NuGet.org/packages/Acme.Sdk." `shouldBe` True
      filter given ["https://github.com/acme/sdk/tree/main", "https://www.nuget.org/profiles/acme"] `shouldBe` []

    it "counts the failure of a package the criteria do not name only when they name none, no other version passed and no release is linked" $ do
      let published criterion body checked = signal SignalPackagePublished (factsOf (reviewOf [criterion] body []) [versionOf package status "It was never published." | (status, package) <- checked])
          failed = (Fail, "@acme/cli")
      published "Publish `@acme/cli-react` 1.0.0 on npm." "" [(Pass, "@acme/cli-react"), failed] `shouldBe` Yes "the published package versions"
      published "Publish `@acme/sdk` on npm." "" [(Unverified, "@acme/sdk"), failed] `shouldBe` Unclear "It was never published."
      published "Publish it on npm." "" [(Pass, "@acme/sdk"), failed] `shouldBe` Yes "the published package versions"
      published "Publish it on npm." "https://github.com/acme/cli/releases/tag/v1.0.0" [failed] `shouldBe` Yes "a registry page or release"
      published "Publish it on npm." "https://www.npmjs.com/package/@acme/cli" [failed] `shouldBe` No "It was never published."

    it "names the promised version that was not published, beside a claimed one that was" $
      signal SignalPackagePublished (factsOf (reviewOf ["Publish @acme/sdk 1.0 on npm."] "" []) [versionOf "@acme/sdk" Pass "@acme/sdk 0.9.0 was published 2026-07-20, by the day of the delivery report.", versionOf "@acme/sdk" Fail "The milestone promises npm @acme/sdk 1.0, but no such version has been published."])
        `shouldBe` No "The milestone promises npm @acme/sdk 1.0, but no such version has been published."

    it "says which of a registry URL and a version the report leaves out, and cannot tell when it gives both" $ do
      let published = answerTo SignalPackagePublished
      published "The DPM component is published for all three platforms."
        `shouldBe` No "No registry URL or package version is given."
      filter ((/= No "A package version is given, but no registry URL.") . published) ["The CLI is published to npm (0.14.0).", "The CLI is released at v1.2.", "The DPM component 0.4.1 is published for all three platforms.", "Run `npm install @acme/cli@12.0.3`.", "Run `go install github.com/acme/cli@v1.2.3`.", "Run `pip install acme==1.2.0`."]
        `shouldBe` []
      filter ((/= No "A registry URL is given, but no package version.") . published) ["Run `dpm add component oci://registry.acme.io/cli:latest`.", "Run `docker pull ghcr.io/acme/cli`.", "The image is docker.io/acme/cli.", "Image: https://Hub.Docker.com/r/acme/cli", "Image: https://github.com/acme/cli/pkgs/container/cli", "Image: https://github.com/orgs/acme/packages/container/package/cli", "The SDK: https://www.npmjs.com/package/@acme/sdk"]
        `shouldBe` []
      filter ((/= Unclear "A registry URL and a package version are given, but the review did not look the package up.") . published) ["Run `dpm add component oci://ghcr.io/acme/cli:12.0.3`.", "Run `docker pull ghcr.io/acme/cli:v1.2`.", "The image ghcr.io/acme/cli is released at v1.2.0.", "Run `helm install cli oci://ghcr.io/acme/cli --version 1.2.0`.", "Run `helm install cli oci://ghcr.io/acme/cli --version=1.2.0`."]
        `shouldBe` []

    it "takes a page of the package beside any version, or a page of its release, for both" $
      filter ((/= Yes "a registry page or release") . answerTo SignalPackagePublished) ["| The SDK | 0.4.0 | https://www.npmjs.com/package/@acme/sdk |", "The SDK v1.2: https://crates.io/crates/acme-sdk", "Version 1.2 of the SDK: https://crates.io/crates/acme-sdk", "Run `pip install acme==1.2` (https://pypi.org/project/acme).", "The image 1.2.0: https://github.com/acme/cli/pkgs/container/cli", "Release: https://github.com/acme/sdk/releases/tag/v2.0.0"]
        `shouldBe` []

    it "cannot tell when the criteria promise a version and the report gives only the page of the package, so that the ask does not stop the review" $ do
      let promising body = signal SignalPackagePublished (factsOf (reviewOf ["v1.0 of the SDK is published on npm."] body []) [])
          noVersion = "A registry URL is given, but no package version."
      map promising ["https://www.npmjs.com/package/@acme/sdk", "Run `docker pull ghcr.io/acme/cli`."] `shouldBe` [Unclear noVersion, No noVersion]

    it "gives the words of a check that could not read the registry, first of one on a package the criteria name, also where the report gives only the page of the package" $ do
      let unread = [versionOf package Unverified ("The npm registry could not be read for " <> package <> ".") | package <- ["@acme/cli", "@acme/sdk"]]
          checked criteria body = signal SignalPackagePublished (factsOf (reviewOf criteria body []) unread)
          fromCli = Unclear "The npm registry could not be read for @acme/cli."
      map (checked []) ["Run `npm install @acme/sdk@1.0.0`.", "https://www.npmjs.com/package/@acme/sdk"] `shouldBe` [fromCli, fromCli]
      checked ["Publish `@acme/sdk` on npm."] "Run `npm install @acme/sdk@1.0.0`." `shouldBe` Unclear "The npm registry could not be read for @acme/sdk."

    it "takes neither a version of the platform nor a number of two parts beside a release word for the package's version" $
      filter ((/= No "No registry URL or package version is given.") . answerTo SignalPackagePublished) ["The CLI is published to npm, pinned per release (Splice 0.6.6 in this build).", "The library is released with 98.75 percent coverage."]
        `shouldBe` []

  describe "the signals that the files the report names are delivered and the versions it names are published" $ do
    it "give the failed check as the reason, not a passing one before it" $
      [signal which (factsOf (reviewOf ["Publish `@acme/cli` on npm."] "" []) [check Map.empty rule Pass "acme/sdk" "It is there.", (check Map.empty rule Fail "acme/cli" "It is not there."){checkCode = Just Absent, checkPackage = Just "@acme/cli"}]) | (which, rule) <- [(SignalNamedFiles, "MS-FILES"), (SignalPackagePublished, "MS-VERSION")]]
        `shouldBe` [No "It is not there.", No "It is not there."]

    it "name the files that a check found absent without failing, as at a guessed commit, and none that a check left open" $ do
      let paths status = check Map.empty "MS-FILES" status "1 path"
          beside code = signal SignalNamedFiles (factsOf (reviewOf [] "" []) [paths Pass "docs/guide.md is there.", (paths Unverified "docs/faq.md is not there."){checkCode = code}])
      map beside [Just Absent, Nothing] `shouldBe` [No "docs/faq.md is not there.", Yes "the files the report names"]
      signal SignalNamedFiles (factsOf (reviewOf [] "" []) [paths Unverified "docs/faq.md may be a file that a build writes."]) `shouldBe` CannotTell

  describe "the signal that the report says where the tests run or what they cover" $ do
    it "finds a CI run and a test count" $
      answerTo SignalTestsExplained "CI at the delivered commit: https://github.com/acme/sdk/actions/runs/4242, 42 tests pass."
        `shouldBe` Yes "a CI run and a test count (42 tests)"

    it "finds the tests the report names by a path: a file, also one under __tests__ or named test_*.py, a folder or a script, and no other path that has test in it, in code, in a code block, in the words of a link or in its address" $ do
      let sdk = "https://github.com/acme/sdk/blob/main/"
          forms path = ["See `" <> path <> "`.", "```\ncat " <> path <> "\n```", "See [" <> path <> "](https://acme.io/guide).", "See [the scenarios](" <> sdk <> path <> ").", "See " <> sdk <> path]
          tests = ["src/__tests__/env.ts", "src/test_ledger.py", "examples/vote/test", "crates/ledger/tests", "scripts/sandbox-test.sh", "scripts/run_tests.sh", "scripts/test-all.sh", "scripts/tests_all.sh"]
          others = ["src/latest/env.ts", "packages/test-kit", "deploy/testnet", "scripts/latest.sh", "scripts/mint-test-token.sh"]
      [form | form <- concatMap forms tests, answerTo SignalTestsExplained form /= Yes "test files by name"] `shouldBe` []
      [form | form <- concatMap forms others, answerTo SignalTestsExplained form /= noTests] `shouldBe` []

    it "finds a link to a folder of tests at the root, and no link that only leads into a repository or a site named test, nor words between two pieces of code" $ do
      answerTo SignalTestsExplained "The scenarios: https://github.com/acme/sdk/tree/main/tests" `shouldBe` Yes "test files by name"
      filter ((/= noTests) . answerTo SignalTestsExplained) ["See https://github.com/acme/test/pull/3", "See [the code](https://github.com/acme/test/blob/main/README.md)", "See https://app.test.acme.io/", "See the [Build/test instructions](https://acme.io/build).", "CI: [build/test](https://github.com/acme/sdk/actions/workflows/ci.yml)", "Run `make`, not tests/ of `core`."]
        `shouldBe` []
  where
    -- what a signal answers of a report that says only this
    answerTo asked body = signal asked (factsOf (reviewOf [] body []) [])
    isYes = \case
      Yes _ -> True
      _ -> False
    holds asked criteria = condition asked (factsOf (reviewOf criteria "" []) [])
    namesOutputs criterion = holds CondCriteriaNameOutputs [criterion]
    saysReproducible criterion = holds CondCriteriaSayReproducible [criterion]
    publishesPackage criterion = holds CondPublishesPackage [criterion]
    -- whether a report that says only this publishes a package
    reportsPackage body = condition CondPublishesPackage (factsOf (reviewOf [] body []) [])
    promisesVersion criterion = holds CondCriteriaPromiseVersion [criterion]
    saysLive criterion = holds CondCriteriaSayLive [criterion]
    namesNetwork criterion = holds CondCriteriaNameNetwork [criterion]
    namesPulls criterion = holds CondCriteriaNamePrs [criterion]
    deliversAudit criterion = holds CondAuditMilestone [criterion]
    countsAdopters criterion = holds CondCriteriaCountAdopters [criterion]
    saysChanged body = condition CondChangeWords (factsOf (reviewOf [] body []) [])
    -- the answer for a guessed acme/sdk, after a later comment that says this
    afterLater body = signal SignalNamedVersion (factsOf (reviewOf [] "Work is in https://github.com/acme/sdk" [guessed]){contextLater = [commentOf 2 body]} [])
    -- the answer for a guessed acme/sdk that the report links at a branch
    branchOrTag = Unclear "The report links acme/sdk at what may be a branch, and a branch can change."
    steps = answerTo SignalTestSteps
    stepsNotRead = Unclear "The review found no build or test command, but a README or docs site that it did not read may give one."
    versions = answerTo SignalVersionsStated
    versionsWithReadme text body = signal SignalVersionsStated (factsOf (reviewOf [] body []) []){factsReadmes = Map.fromList [("acme/sdk", text)]}
    deploymentUrl criterion body = signal SignalDeploymentUrl (factsOf (reviewOf [criterion] body []) [])
    nodeSteps = answerTo SignalNodeSteps
    noNodeCommand = No "The report gives no build or test command, log, CI run or update IDs for the steps that need a node."
    noTests = No "The report links no CI run, gives no count of its tests and names no test file."
    usage = answerTo SignalUsageSources
    docsEntry criteria body = signal SignalDocsEntry (factsOf (reviewOf criteria body [guessed]) [])
    docsMatch readmes checks = signal SignalDocsMatch (factsOf (reviewOf [] "" []) checks){factsReadmes = Map.fromList readmes}
    readme body = docsMatch [("acme/sdk", body)] []
    -- whether the answer is No, with these words in its reason
    noWith quote = \case
      No why -> quote `T.isInfixOf` why
      _ -> False
    adopters criteria body = signal SignalAdopters (factsOf (reviewOf criteria body []) [])
    noParty = No "The criteria count apps or validators, and the report does not give a party ID for each. The review found the adopters, with links."
    -- the adopters of a report that links two Featured Apps, after these later comments
    appsAfterLater bodies = signal SignalAdopters (factsOf (reviewOf ["At least 5 Featured Apps use the SDK."] "Featured Apps using the SDK: [Acme Pay](https://acme.io), [Beta Wallet](https://beta.example)" []){contextLater = zipWith commentOf [2 ..] bodies} [])

guessed :: Target
guessed = Target{targetRepo = "acme/sdk", targetSha = "fedcba9876543210fedcba9876543210fedcba98", targetHow = "guessed", targetGuessed = True, targetBeforeReport = False, targetAlsoNamed = []}

-- | A context with the given criteria, report text and targets. The
-- criteria are given as Markdown, and the text of each is what a reader
-- sees of it.
reviewOf :: [Text] -> Text -> [Target] -> Context
reviewOf criteria body targets =
  Context
    { contextIssue = IssueRef{issueRefNumber = 1, issueRefTitle = "Milestone 1", issueRefUrl = "", issueRefState = Open, issueRefBody = ""}
    , contextSpec =
        M.Spec
          { M.specSource = FromProposal
          , M.specMilestone = Just "1"
          , M.specCriteria = numbered Nothing 0 (zipWith (draft Acceptance) criteria [1 ..])
          , M.specNotJudged = []
          , M.specProposal = Nothing
          , M.specChampionLines = []
          , M.specOrganization = Nothing
          , M.specNotes = []
          }
    , contextDelivery = [commentOf 1 body]
    , contextLater = []
    , contextEarlier = []
    , contextOthers = []
    , contextTargets = targets
    }

-- | A comment of the grantee's, with its id and text.
commentOf :: Int -> Text -> ReportComment
commentOf ident body = ReportComment{reportId = ident, reportAuthor = "grantee", reportCreatedAt = posixSecondsToUTCTime 0, reportEditedAt = Nothing, reportUrl = "", reportBody = body}

-- | An MS-VERSION check of the given npm package, with its status and its
-- sentence.
versionOf :: Text -> Status -> Text -> Check
versionOf package status detail = (check mempty "MS-VERSION" status ("npm " <> package <> "@1.0.0") detail){checkPackage = Just package}

-- | A party ID with the given name.
partyOf :: Text -> Text
partyOf name = name <> "::1220" <> T.replicate 64 "a"
