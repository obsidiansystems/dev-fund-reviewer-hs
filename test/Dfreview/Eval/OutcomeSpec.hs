module Dfreview.Eval.OutcomeSpec (spec) where

import Data.Text (Text)
import Dfreview.Eval.Outcome
import Dfreview.Eval.Sheet (GraderVerdict (..), SheetCriterion (..))
import Dfreview.Eval.TestSheet (criterion)
import Dfreview.Types.Verdict (ItemVerdict (..), Refutation (..), Verdict (..))
import Test.Hspec

-- | Criterion A1 with the grader's verdict, whether the bot could have
-- checked it, and whether deciding it needs a quality call.
judged :: Maybe GraderVerdict -> Maybe Bool -> Maybe Bool -> SheetCriterion
judged verdict checkable qualityCall = (criterion verdict){sheetCriterionCheckable = checkable, sheetCriterionQualityCall = qualityCall}

-- | The bot's verdict on an item.
said :: Text -> Verdict -> ItemVerdict
said item verdict = ItemVerdict{verdictItem = item, verdictVerdict = verdict, verdictReason = "", verdictChecked = Nothing, verdictClaims = [], verdictRefutation = Just Confirmed}

spec :: Spec
spec = describe "Dfreview.Eval.Outcome" $ do
  describe "botOutcome" $ do
    it "gives a missing outcome where the bot gave no verdict, and each verdict's own otherwise" $
      map botOutcome (Nothing : [Just (said "A1" v) | v <- [Met, Partly, NotMet, CannotVerify, HeadsUp]])
        `shouldBe` [OutcomeMissing, OutcomeMet, OutcomePartly, OutcomeNotMet, OutcomeCannotVerify, OutcomeHeadsUp]

  describe "verdictFor" $
    it "finds the bot's verdict on an item, and none on an item it did not judge" $ do
      let verdicts = [said "A1" Met, said "A2" NotMet]
      map (fmap verdictVerdict . verdictFor verdicts) ["A2", "A3"] `shouldBe` [Just NotMet, Nothing]

  describe "acceptable" $ do
    it "leaves out the grader's verdict where deciding needs a quality call" $
      acceptableVerdict (acceptable (judged (Just GraderMet) (Just True) (Just True))) `shouldBe` Nothing

    it "takes no verdict from a grader's Can't verify" $ do
      acceptableVerdict (acceptable (judged (Just GraderCannotVerify) (Just True) (Just False))) `shouldBe` Nothing
      map graderVerdict [minBound .. maxBound] `shouldBe` [Just Met, Just Partly, Just NotMet, Nothing]

    it "accepts Can't verify only where the grader set that the bot could not have checked" $
      [acceptableCannotVerify (acceptable (judged (Just GraderMet) checkable (Just False))) | checkable <- [Just False, Just True, Nothing]]
        `shouldBe` [True, False, False]

  describe "acceptedOutcomes" $ do
    it "lists a heads-up, Can't verify and the grader's verdict, in that order" $
      acceptedOutcomes (Acceptable{acceptableHeadsUp = True, acceptableCannotVerify = True, acceptableVerdict = Just Partly})
        `shouldBe` [OutcomeHeadsUp, OutcomeCannotVerify, OutcomePartly]

    it "lists Can't verify for no grader's answer but where the bot could not have checked, and never a missing outcome" $ do
      let everyAnswer = [acceptable (judged v (Just True) q) | v <- Nothing : map Just [minBound .. maxBound], q <- [Nothing, Just True, Just False]]
      filter (OutcomeCannotVerify `elem`) (map acceptedOutcomes everyAnswer) `shouldBe` []
      any ((OutcomeMissing `elem`) . acceptedOutcomes) everyAnswer `shouldBe` False

  describe "agrees" $ do
    it "takes a heads-up only where the criterion needs a quality call" $ do
      agrees (acceptable (judged (Just GraderMet) (Just True) (Just True))) OutcomeHeadsUp `shouldBe` True
      agrees (acceptable (judged (Just GraderMet) (Just True) (Just False))) OutcomeHeadsUp `shouldBe` False

    it "takes Can't verify only where the bot could not have checked" $ do
      agrees (acceptable (judged (Just GraderMet) (Just False) (Just False))) OutcomeCannotVerify `shouldBe` True
      agrees (acceptable (judged (Just GraderMet) (Just True) (Just False))) OutcomeCannotVerify `shouldBe` False

    it "otherwise takes the grader's own verdict, Not met included" $ do
      agrees (acceptable (judged (Just GraderPartly) (Just True) (Just False))) OutcomePartly `shouldBe` True
      agrees (acceptable (judged (Just GraderPartly) (Just True) (Just False))) OutcomeMet `shouldBe` False
      agrees (acceptable (judged (Just GraderNotMet) (Just True) (Just False))) OutcomeNotMet `shouldBe` True

    it "never takes a missing verdict" $
      agrees (acceptable (judged (Just GraderMet) (Just True) (Just False))) OutcomeMissing `shouldBe` False
