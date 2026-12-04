-- | What a consumer notices of the pure parts of 'Dfreview.Job.Checks':
-- the comments under a cutoff, the checks a guessed commit softens, and the
-- delivery and spec checks.
module Dfreview.Job.ChecksSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.GitHub (Comment (..))
import Dfreview.Job.Checks (asOfCutoff, atGuess, deliveryCheck, specChecks)
import Dfreview.Types.Check (Check (..), Severity (..), Status (..))
import Dfreview.Types.Milestone
  ( Criterion (..)
  , CriterionKind (..)
  , ReportComment (..)
  , Spec (..)
  , SpecSource (..)
  , Target (..)
  )
import Data.Time (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Test.Hspec (describe, it, shouldBe)
import Test.Hspec qualified as Hspec

-- | A test time on a fixed day.
at :: Int -> Int -> UTCTime
at dayOfMonth hour = UTCTime (fromGregorian 2026 1 dayOfMonth) (fromIntegral hour * 3600)

comment :: Int -> UTCTime -> UTCTime -> Comment
comment ident created updated =
  Comment
    { commentId = ident
    , commentAuthor = "acme"
    , commentBody = "A comment."
    , commentCreatedAt = created
    , commentUpdatedAt = updated
    , commentUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-" <> T.pack (show ident)
    }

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
    , criterionKind = if "D" `T.isPrefixOf` ident then Deliverable else Acceptance
    , criterionText = text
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
    , specChampionLine = Nothing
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
    }

target :: Text -> Bool -> Target
target repo guessed =
  Target
    { targetRepo = repo
    , targetSha = "abc0123456789abcdef0123456789abcdef01234"
    , targetHow = "last commit before the delivery report"
    , targetGuessed = guessed
    , targetBeforeReport = False
    }

spec :: Hspec.Spec
spec = do
  describe "asOfCutoff" $ do
    it "keeps every comment when the review reads the issue as it is now" $ do
      let comments = [comment 1 (at 5 10) (at 5 10), comment 2 (at 6 10) (at 6 10)]
      asOfCutoff Nothing comments `shouldBe` (comments, [])

    it "keeps only the comments created by the cutoff and notes a kept edit after it" $ do
      let kept = comment 1 (at 4 10) (at 7 10)
          dropped = comment 2 (at 9 10) (at 9 10)
          (comments, notes) = asOfCutoff (Just (at 5 12)) [kept, dropped]
      map commentId comments `shouldBe` [1]
      notes `shouldBe` ["1 comment kept by the review was edited after the cutoff, so the review does not read the edit."]

    it "counts every kept comment whose edit is after the cutoff" $ do
      let edited = comment 1 (at 4 10) (at 7 10)
          editedToo = comment 2 (at 5 10) (at 8 10)
          untouched = comment 3 (at 5 11) (at 5 11)
      snd (asOfCutoff (Just (at 5 12)) [edited, editedToo, untouched])
        `shouldBe` ["2 comments kept by the review were edited after the cutoff, so the review does not read the edit."]

  describe "atGuess" $ do
    it "softens a failure whose subject names a guessed repository" $ do
      let check = atGuess [target "acme/sdk" True] (failedCheck "MS-FILES" "acme/sdk at the delivered commit")
      checkStatus check `shouldBe` Unverified
      checkAtGuess check `shouldBe` True

    it "leaves a failure at a fixed commit alone" $ do
      let check = atGuess [target "acme/sdk" False] (failedCheck "MS-REF" "acme/sdk")
      checkStatus check `shouldBe` Fail
      checkAtGuess check `shouldBe` False

    it "leaves a passing check alone even when its repository is guessed" $ do
      let passing = (failedCheck "MS-FILES" "acme/sdk") {checkStatus = Pass}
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

  describe "deliveryCheck" $ do
    it "says the issue holds none when there is no report" $ do
      map checkStatus (deliveryCheck []) `shouldBe` [Unverified]
      map checkDetail (deliveryCheck []) `shouldBe` ["none found"]
      map checkUrl (deliveryCheck []) `shouldBe` [Nothing]

    it "names the author and the day of a report" $ do
      let checks = deliveryCheck [report "We delivered." (at 5 10)]
      map checkStatus checks `shouldBe` [Pass]
      map checkDetail checks `shouldBe` ["1 delivery comment by acme, first on 2026-01-05"]
      map checkUrl checks
        `shouldBe` [Just "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-11"]

  describe "specChecks" $ do
    it "says where the lists were read from and how many of each" $ do
      let filled =
            emptySpec
              { specCriteria = [criterion "D1" "The SDK.", criterion "D2" "The docs.", criterion "A1" "Tests pass."]
              }
          checks = specChecks filled
      map checkStatus checks `shouldBe` [Pass]
      map checkDetail checks
        `shouldBe` ["2 deliverables and 1 acceptance criterion of its own, read from the proposal"]

    it "names the issue body when the criteria were read from it" $ do
      let fromIssue =
            emptySpec
              { specSource = FromIssue "the proposal has no section for this milestone"
              , specCriteria = [criterion "A1" "Tests pass."]
              }
          checks = specChecks fromIssue
      map checkDetail checks
        `shouldBe` ["0 deliverables and 1 acceptance criterion of its own, read from the issue body, because the proposal has no section for this milestone"]

    it "is unverified when no list was found" $ do
      map checkStatus (specChecks emptySpec) `shouldBe` [Unverified]
      map checkDetail (specChecks emptySpec) `shouldBe` ["no list found"]
