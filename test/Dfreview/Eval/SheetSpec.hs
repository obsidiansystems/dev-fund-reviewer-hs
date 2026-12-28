module Dfreview.Eval.SheetSpec (spec) where

import Data.Text qualified as T
import Dfreview.Eval.Frame (Stratum (..))
import Dfreview.Eval.Outcome (Outcome (..))
import Dfreview.Eval.Score (CriterionScore (..), MilestoneScore (..), scoreMilestone)
import Dfreview.Eval.Sheet
import Dfreview.Eval.TestSheet (criterion, fixtureRecord, record, sheet)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..), ReportComment (..), SpecSource (..))
import Test.Hspec

-- | A blind input with two delivery comments, the first with its link on
-- its second line.
blindInput :: BlindInput
blindInput =
  BlindInput
    { blindIssue = 7
    , blindTitle = "Test milestone 1"
    , blindUrl = "https://example.test/issues/7"
    , blindCutoff = Just "2026-06-30T13:03:42Z"
    , blindCriteriaSource = "the approved proposal"
    , blindCriteria = [criterion Nothing]
    , blindDelivery =
        [ DeliveryComment{deliveryCommentUrl = "https://example.test/c1", deliveryCommentTime = "2026-06-30T13:03:42Z", deliveryCommentBody = "Done.\nSee [docs](https://acme.test/docs/)."}
        , DeliveryComment{deliveryCommentUrl = "https://example.test/c2", deliveryCommentTime = "2026-07-01T10:00:00Z", deliveryCommentBody = "[repo](https://github.com/acme/tool)"}
        ]
    }

spec :: Spec
spec = describe "Dfreview.Eval.Sheet" $ do
  describe "step1Gaps" $ do
    it "accepts a filled-in criterion" $
      step1Gaps (sheet (Just GraderMet) Nothing) `shouldBe` []

    it "asks for a verdict, and for the problems of a sent-back milestone" $ do
      step1Gaps (sheet Nothing Nothing) `shouldBe` ["A1: no verdict"]
      step1Gaps (sheet (Just GraderMet) (Just [])) `shouldBe` ["problems: none. A sent-back milestone has at least one problem a reviewer raised"]

    it "asks whether a criterion is checkable and needs a quality call, and why one is not checkable" $ do
      let unset = (criterion (Just GraderMet)){sheetCriterionCheckable = Nothing, sheetCriterionQualityCall = Nothing}
          notCheckable = (criterion (Just GraderMet)){sheetCriterionCheckable = Just False}
      step1Gaps (sheet (Just GraderMet) Nothing){step1Criteria = [unset]} `shouldBe` ["A1: checkable is not set", "A1: qualityCall is not set"]
      step1Gaps (sheet (Just GraderMet) Nothing){step1Criteria = [notCheckable]} `shouldBe` ["A1: why is not set, though the criterion is not checkable"]

    it "refuses a sheet without criteria, and one that is not a blind step 1" $ do
      step1Gaps (sheet (Just GraderMet) Nothing){step1Criteria = []}
        `shouldBe` ["criteria: none. A milestone has criteria: add the ones the bot did not read as X1, X2, and so on"]
      step1Gaps (sheet (Just GraderMet) Nothing){step1Version = 2} `shouldBe` ["not a step-1 sheet of dfreview eval sheet blind"]

  describe "blindInputOf" $ do
    it "refuses a run that left no checks" $
      blindInputOf record `shouldBe` Left "the run of 7 left no checks.json; run it again before grading"

    it "gives a criterion with the bot's text and kind, and none of the grader's answers" $
      blankCriterion Criterion{criterionId = "A2", criterionKind = Acceptance, criterionText = "the tests pass", criterionRaw = Nothing, criterionLine = 12}
        `shouldBe` SheetCriterion
          { sheetCriterionId = "A2"
          , sheetCriterionKind = "acceptance"
          , sheetCriterionText = "the tests pass"
          , sheetCriterionLine = Just 12
          , sheetCriterionVerdict = Nothing
          , sheetCriterionCheckable = Nothing
          , sheetCriterionWhy = Nothing
          , sheetCriterionQualityCall = Nothing
          , sheetCriterionNote = ""
          }

    it "says where the criteria came from" $
      map criteriaSource [FromProposal, FromIssue "the issue names no proposal"]
        `shouldBe` ["the approved proposal, as the checks job read it", "the issue body, because the issue names no proposal"]

    it "takes a delivery comment at its last edit" $
      deliveryCommentOf
        ReportComment
          { reportId = 1
          , reportAuthor = "team"
          , reportCreatedAt = read "2026-06-30 13:03:42 UTC"
          , reportEditedAt = Just (read "2026-07-01 10:00:00 UTC")
          , reportUrl = "https://example.test/issues/7#issuecomment-1"
          , reportBody = "done"
          }
        `shouldBe` DeliveryComment{deliveryCommentUrl = "https://example.test/issues/7#issuecomment-1", deliveryCommentTime = "2026-07-01T10:00:00Z", deliveryCommentBody = "done"}

  describe "blindSheet" $ do
    it "lists the criteria the run read, so that each pairs with the run's verdict on it" $ do
      rec <- fixtureRecord
      input <- either (fail . T.unpack) pure (blindInputOf rec)
      let blank = blindSheet "00" input (Just Accepted) []
      [(criterionScoreId c, criterionScoreBot c) | c <- milestoneScoreCriteria (scoreMilestone blank rec)] `shouldBe` [("A1", OutcomeCannotVerify)]

    it "lists each delivery comment, and its links without a trailing slash, with the comment they are in" $ do
      let blank = blindSheet "00" blindInput (Just Accepted) []
      step1Delivery blank `shouldBe` [("https://example.test/c1", "2026-06-30T13:03:42Z"), ("https://example.test/c2", "2026-07-01T10:00:00Z")]
      [(sheetLinkUrl l, sheetLinkText l, sheetLinkComment l, sheetLinkLine l) | l <- step1Links blank]
        `shouldBe` [("https://acme.test/docs", "docs", 1, 2), ("https://github.com/acme/tool", "repo", 2, 1)]

    it "asks for the problems of a sent-back milestone only" $
      map (\stratum -> step1Problems (blindSheet "00" blindInput stratum [])) [Just SentBack, Just Accepted, Nothing] `shouldBe` [Just [], Nothing, Nothing]

    it "cuts the title to one line of 300 characters, and lists each flag once, in order" $ do
      let blank = blindSheet "00" blindInput{blindTitle = T.replicate 400 "x"} Nothing ["twin", "late", "twin"]
      (T.length (step1Title blank), T.takeEnd 1 (step1Title blank)) `shouldBe` (300, "…")
      step1Flags blank `shouldBe` ["late", "twin"]

  describe "shortText" $ do
    it "makes one line of a text, a control character and a run of white space one space" $
      shortText "a\SOHb\n\n  c\t" 20 `shouldBe` "a b c"

    it "cuts a longer text with an ellipsis, at exactly the length" $
      map (`shortText` 4) ["abcd", "abcdef"] `shouldBe` ["abcd", "abc…"]
