module Dfreview.Eval.PlanSpec (spec) where

import Data.Aeson (Value, eitherDecode, encode, toJSON)
import Data.Either (isLeft)
import Dfreview.Eval.Draw.Plan
import Dfreview.Eval.Frame (Confidence (..), Stratum (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Draw.Plan" $ do
  it "writes the default plan in the shape eval/heldout.json holds" $
    Right (toJSON defaultPlan)
      `shouldBe` ( eitherDecode
                     "{\"total\":20,\"sentBackCap\":10,\"sentBackMin\":1,\
                     \\"minConfidence\":{\"accepted\":\"high\",\"sent-back\":\"high\"},\
                     \\"inScope\":[\"project\",\"da-187-monthly\"]}"
                     :: Either String Value
                 )

  it "reads back the plan it writes" $
    eitherDecode (encode defaultPlan) `shouldBe` Right defaultPlan

  it "finds nothing impossible in the default plan" $
    planProblems defaultPlan `shouldBe` []

  it "names what makes a plan impossible" $ do
    planProblems defaultPlan{planSentBackMin = 5, planSentBackCap = 3}
      `shouldBe` ["the sent-back floor, 5, is above its cap, 3"]
    planProblems defaultPlan{planSentBackCap = 30}
      `shouldBe` ["the sent-back cap, 30, is above the total, 20"]
    planProblems defaultPlan{planInScope = []} `shouldBe` ["no kind is in scope"]

  it "refuses to read an impossible plan" $
    (eitherDecode (encode defaultPlan{planSentBackMin = 11}) :: Either String Plan) `shouldSatisfy` isLeft

  it "gives each stratum its own value" $ do
    let floors = PerStratum{forAccepted = High, forSentBack = Medium}
    forStratum Accepted floors `shouldBe` High
    forStratum SentBack floors `shouldBe` Medium
