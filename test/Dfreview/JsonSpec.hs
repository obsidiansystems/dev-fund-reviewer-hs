-- | The word of an enumeration, as the texts for the model write it.
module Dfreview.JsonSpec (spec) where

import Dfreview.Json (enumWord)
import Dfreview.Types.Evidence (MapStatus (..))
import Dfreview.Types.Verdict (Verdict (..))
import Test.Hspec

spec :: Spec
spec =
  describe "enumWord" $ do
    it "gives the word that JSON writes for a constructor, without the quotes" $ do
      enumWord CannotVerify `shouldBe` "cannot_verify"
      enumWord MapNotDelivered `shouldBe` "not_delivered"

    it "gives the JSON text of a value that JSON does not write as a string" $
      enumWord [Met, NotMet] `shouldBe` "[\"met\",\"not_met\"]"
