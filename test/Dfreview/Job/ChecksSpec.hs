-- | What a consumer notices of the pure parts of 'Dfreview.Job.Checks':
-- the comments under a cutoff, the repositories that were not read, the
-- checks a guessed commit softens, and the delivery and spec checks.
module Dfreview.Job.ChecksSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Dfreview.Checks.TestInput (outcome)
import Dfreview.Config.Limits (ReadLimits (..))
import Dfreview.Job.Checks (atGuess, deliveryCheck, guessNotes, pastLimitChecks, resolvedTargets, specChecks)
import Dfreview.Types.Check (Check (..), Severity (..), Status (..))
import Dfreview.Types.Milestone
  ( Criterion (..)
  , CriterionKind (..)
  , Proposal (..)
  , ReportComment (..)
  , Spec (..)
  , SpecSource (..)
  , Target (..)
  )
import Dfreview.Types.TestMilestone (openProposal)
import Test.Hspec (describe, it, shouldBe)
import Test.Hspec qualified as Hspec

-- | A test time on a fixed day.
at :: Int -> Int -> UTCTime
at dayOfMonth hour = UTCTime (fromGregorian 2026 1 dayOfMonth) (fromIntegral hour * 3600)

report :: Text -> UTCTime -> ReportComment
report body created =
  ReportComment
    { reportId = 11
    , reportAuthor = "acme"
    , reportCreatedAt = created
    , reportEditedAt = Nothing
    , reportUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-11"
    , reportBody = body
    }

criterion :: Text -> Text -> Criterion
criterion ident text =
  Criterion
    { criterionId = ident
    , criterionKind = if T.take 1 (T.toUpper ident) == "D" then Deliverable else Acceptance
    , criterionText = text
    , criterionRaw = Nothing
    , criterionLine = 1
    }

emptySpec :: Spec
emptySpec =
  Spec
    { specSource = FromProposal
    , specMilestone = Just "2"
    , specCriteria = []
    , specNotJudged = []
    , specProposal = Nothing
    , specChampionLines = []
    , specOrganization = Nothing
    , specNotes = []
    }

failedCheck :: Text -> Text -> Check
failedCheck rule subject =
  Check
    { checkRule = rule
    , checkStatus = Fail
    , checkSubject = subject
    , checkDetail = "Something failed."
    , checkSeverity = Major
    , checkUrl = Nothing
    , checkLine = Nothing
    , checkCode = Nothing
    , checkAtGuess = False
    , checkTests = Nothing
    , checkPackage = Nothing
    }

target :: Text -> Bool -> Target
target repo guessed =
  Target
    { targetRepo = repo
    , targetSha = "abc0123456789abcdef0123456789abcdef01234"
    , targetHow = "last commit before the delivery report"
    , targetGuessed = guessed
    , targetBeforeReport = False
    , targetAlsoNamed = []
    }

spec :: Hspec.Spec
spec = do
  describe "resolvedTargets" $
    it "takes a repository with no commit for unresolved, whether its cited commit or the guessed one could not be read, and each one past the limit" $ do
      let known = [target "acme/sdk" True, target "acme/docs" False]
          noCommit = [(target "acme/cli" True){targetSha = ""}, (target "acme/web" False){targetSha = ""}]
      resolvedTargets (noCommit <> known) ["acme/app"] `shouldBe` (known, ["acme/cli", "acme/web", "acme/app"])
      map (resolvedTargets known) [["acme/app"], []] `shouldBe` [(known, ["acme/app"]), (known, [])]

  describe "pastLimitChecks" $
    it "names the repositories that the review did not read, and says how many it reads, and nothing when it read every one" $ do
      let limits = ReadLimits{readLinksPerReport = 10, readReposPerReport = 6, readBodyBytes = 1_000_000}
          said = map outcome . pastLimitChecks mempty limits
      said [] `shouldBe` []
      said ["acme/app"] `shouldBe` [(Unverified, "The review reads at most 6 of the delivered repositories, so it did not read acme/app.")]
      said ["acme/app", "acme/web"] `shouldBe` [(Unverified, "The review reads at most 6 of the delivered repositories, so it did not read acme/app and acme/web.")]
      said (map ("acme/" <>) ["a", "b", "c", "d", "e", "f", "g", "h", "i"])
        `shouldBe` [(Unverified, "The review reads at most 6 of the delivered repositories, so it did not read acme/a, acme/b, acme/c, acme/d, acme/e, acme/f, acme/g, acme/h and 1 more.")]

  describe "atGuess" $ do
    it "softens a failure whose subject names a guessed repository" $ do
      let check = atGuess [target "acme/sdk" True] (failedCheck "MS-FILES" "acme/sdk at the delivered commit")
      checkStatus check `shouldBe` Unverified
      checkAtGuess check `shouldBe` True

    it "softens a failed check of a file the report links in a guessed repository, as it was made at the guessed commit" $
      checkStatus (atGuess [target "acme/sdk" True, target "acme/docs" False] (failedCheck "MS-EVIDENCE" "https://github.com/acme/sdk/blob/main/docs/guide.md")) `shouldBe` Unverified

    it "softens a failed check of a folder linked in a guessed repository whatever the letter case of its name, but not one of a file in a fixed repository" $ do
      let linkedAt = checkStatus . atGuess [target "acme/sdk" True, target "acme/docs" False] . failedCheck "MS-EVIDENCE"
      linkedAt "https://github.com/Acme/SDK/tree/main/docs" `shouldBe` Unverified
      linkedAt "https://github.com/acme/docs/blob/main/guide.md" `shouldBe` Fail

    it "softens a failed check of a CI run linked in a guessed repository, which was held to the guessed commit, and not one of a run in a fixed repository" $ do
      let ranIn = checkStatus . atGuess [target "acme/sdk" True, target "acme/docs" False] . failedCheck "AT-TRACE"
      map ranIn ["https://github.com/acme/sdk/actions/runs/7", "https://github.com/acme/docs/actions/runs/7"] `shouldBe` [Unverified, Fail]

    it "leaves a failed check of a guessed repository's pull request, release or package alone, as it was not made at the guessed commit" $ do
      let found = map (atGuess [target "acme/sdk" True] . failedCheck "MS-EVIDENCE") ["https://github.com/acme/sdk/pull/12", "https://github.com/acme/sdk/releases/tag/v1.4.0", "https://www.npmjs.com/package/@acme/sdk"]
      map checkStatus found `shouldBe` [Fail, Fail, Fail]
      map checkAtGuess found `shouldBe` [False, False, False]

    it "softens a failed check of a guessed repository's tree, whose subject starts with the repository, though another target is fixed" $ do
      let check = atGuess [target "acme/sdk" True, target "acme/docs" False] (failedCheck "MS-CI" "acme/sdk CI at 0123456789ab")
      checkStatus check `shouldBe` Unverified
      checkAtGuess check `shouldBe` True

    it "softens a failed check of a guessed repository's tree whose subject is the repository alone, or puts a colon after it, though another target is fixed" $
      map (checkStatus . atGuess [target "acme/sdk" True, target "acme/docs" False] . failedCheck "MS-NAMES") ["acme/sdk", "acme/sdk: environment its tests read"]
        `shouldBe` [Unverified, Unverified]

    it "leaves a failed check of another repository alone, though its name starts as a guessed repository's does" $
      checkStatus (atGuess [target "acme/sdk" True, target "acme/sdk-cli" False] (failedCheck "MS-LICENSE" "acme/sdk-cli")) `shouldBe` Fail

    it "leaves a failure at a fixed commit alone" $ do
      let check = atGuess [target "acme/sdk" False] (failedCheck "MS-REF" "acme/sdk")
      checkStatus check `shouldBe` Fail
      checkAtGuess check `shouldBe` False

    it "leaves the failed MS-REF check of a guessed repository alone, as the report cites what the repository does not have" $ do
      let check = atGuess [target "acme/sdk" True] (failedCheck "MS-REF" "acme/sdk")
      checkStatus check `shouldBe` Fail
      checkAtGuess check `shouldBe` False

    it "leaves a passing check alone even when its repository is guessed" $ do
      let passing = (failedCheck "MS-FILES" "acme/sdk"){checkStatus = Pass}
          check = atGuess [target "acme/sdk" True] passing
      checkStatus check `shouldBe` Pass
      checkAtGuess check `shouldBe` False

    it "softens a delivered-tree check when every target is guessed" $ do
      let check = atGuess [target "acme/sdk" True, target "acme/docs" True] (failedCheck "MS-NAMES" "README")
      checkStatus check `shouldBe` Unverified
      checkAtGuess check `shouldBe` True

    it "leaves a delivered-tree check alone when a target is fixed" $ do
      let check = atGuess [target "acme/sdk" True, target "acme/docs" False] (failedCheck "MS-NAMES" "README")
      checkStatus check `shouldBe` Fail

    it "softens a test log that names no delivered commit when every target is guessed" $
      checkStatus (atGuess [target "acme/sdk" True] (failedCheck "AT-TRACE" "Test log")) `shouldBe` Unverified

    it "softens the failed checks of a posted test log while one target is guessed, as the log may be of that repository, and not when every target is fixed" $ do
      let ofLog targets = map (checkStatus . atGuess targets . failedCheck "AT-TRACE") ["Test log", "Test names"]
      ofLog [target "acme/sdk" True, target "acme/docs" False] `shouldBe` [Unverified, Unverified]
      ofLog [target "acme/docs" False] `shouldBe` [Fail, Fail]

  describe "guessNotes" $
    it "names the repositories whose version the report does not fix and says which commit the checks read instead, and nothing when it fixes every one" $ do
      guessNotes [target "acme/sdk" True, target "acme/docs" False, target "acme/cli" True]
        `shouldBe` ["The delivered version of acme/sdk and acme/cli is not fixed by the delivery report, so the checks read a commit the bot took as delivered: the head at the report of the branch that it links, or else of the default branch, or the last commit dated before it where GitHub's record of pushes does not reach back or could not be read."]
      guessNotes [target "acme/docs" False] `shouldBe` []

  describe "deliveryCheck" $ do
    it "says the issue holds none when there is no report" $ do
      map checkStatus (deliveryCheck [] []) `shouldBe` [Unverified]
      map checkDetail (deliveryCheck [] []) `shouldBe` ["none found"]
      map checkUrl (deliveryCheck [] []) `shouldBe` [Nothing]

    it "says that none is from an account linked to the grant, and names as code the accounts outside it that posted one" $ do
      map checkStatus (deliveryCheck ["outsider", "other"] []) `shouldBe` [Unverified]
      map checkDetail (deliveryCheck ["outsider", "other"] [])
        `shouldBe` ["none found from an account linked to the grant; report by `outsider` and `other`, not linked to the grant, not read"]

    it "names the author and the day of a report" $ do
      let checks = deliveryCheck [] [report "We delivered." (at 5 10)]
      map checkStatus checks `shouldBe` [Pass]
      map checkDetail checks `shouldBe` ["1 delivery comment by acme, first on 2026-01-05"]
      map checkUrl checks
        `shouldBe` [Just "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-11"]

    it "names the author of several comments once, with the days of the first and of the last" $
      map checkDetail (deliveryCheck [] [report "We delivered." (at 5 10), report "The docs too." (at 6 10), report "The tests too." (at 6 12), report "All of it is merged." (at 9 10)])
        `shouldBe` ["4 delivery comments by acme, first on 2026-01-05 and last on 2026-01-09"]

    it "gives one day for several comments of the same day" $
      map checkDetail (deliveryCheck [] [report "We delivered." (at 5 10), report "The docs too." (at 5 12)])
        `shouldBe` ["2 delivery comments by acme, first on 2026-01-05"]

    it "gives the day of the last edit when it is later than that of the last comment" $ do
      let edited time = (report "We delivered." (at 5 10)){reportEditedAt = Just time}
          details = map checkDetail . deliveryCheck []
      details [edited (at 5 12)] `shouldBe` ["1 delivery comment by acme, first on 2026-01-05"]
      details [edited (at 8 9)] `shouldBe` ["1 delivery comment by acme, first on 2026-01-05 and last edited on 2026-01-08"]
      details [edited (at 8 9), report "The docs too." (at 6 10)]
        `shouldBe` ["2 delivery comments by acme, first on 2026-01-05, last on 2026-01-06 and last edited on 2026-01-08"]
      details [edited (at 8 9), report "The docs too." (at 9 10)]
        `shouldBe` ["2 delivery comments by acme, first on 2026-01-05 and last on 2026-01-09"]

    it "names no account outside the grant beside a report of the grantee set" $
      map checkDetail (deliveryCheck ["outsider"] [report "We delivered." (at 5 10)])
        `shouldBe` ["1 delivery comment by acme, first on 2026-01-05"]

  describe "specChecks" $ do
    it "says where the lists were read from and how many of each, and links the milestone's section of the proposal, or all of it when no section is known" $ do
      let filled =
            emptySpec
              { specCriteria = [criterion "D1" "The SDK.", criterion "D2" "The docs.", criterion "A1" "Tests pass."]
              , specProposal = Just openProposal{proposalSection = Just (40, 72)}
              }
          checks = specChecks filled
      map checkStatus checks `shouldBe` [Pass]
      map checkDetail checks
        `shouldBe` ["2 deliverables and 1 acceptance criterion, read from the proposal"]
      map checkUrl checks `shouldBe` [Just "https://github.com/canton-foundation/canton-dev-fund/blob/abc123/proposals/acme.md?plain=1#L40-L72"]
      map (map checkUrl . specChecks) [filled{specProposal = Just openProposal}, filled{specProposal = Nothing}]
        `shouldBe` [[Just "https://github.com/canton-foundation/canton-dev-fund/blob/abc123/proposals/acme.md"], [Nothing]]

    it "names the issue body when the criteria were read from it" $ do
      let fromIssue =
            emptySpec
              { specSource = FromIssue "the proposal has no section for this milestone"
              , specCriteria = [criterion "A1" "Tests pass."]
              }
          checks = specChecks fromIssue
      map checkDetail checks
        `shouldBe` ["0 deliverables and 1 acceptance criterion, read from the issue body, because the proposal has no section for this milestone"]
      map checkUrl checks `shouldBe` [Nothing]

    it "counts a lowercase-d criterion as a deliverable" $ do
      let filled = emptySpec{specCriteria = [criterion "d1" "The SDK."]}
      map checkDetail (specChecks filled)
        `shouldBe` ["1 deliverable and 0 acceptance criteria, read from the proposal"]

    it "is unverified when no list was found" $ do
      map checkStatus (specChecks emptySpec) `shouldBe` [Unverified]
      map checkDetail (specChecks emptySpec) `shouldBe` ["no list found"]
