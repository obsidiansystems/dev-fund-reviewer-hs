-- | What the verdict tools tell the model about the verdict it sets.
module Dfreview.Agent.Tools.VerdictsSpec (spec) where

import Data.Aeson (eitherDecodeStrict')
import Data.Text.Encoding (encodeUtf8)
import Dfreview.Agent.Tools.Verdicts (verdictForms)
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "verdictForms" $ do
    it "shows the model a verdict and a heads-up in the forms that code reads" $
      fmap (map (\v -> (verdictVerdict v, verdictChecked v))) (traverse verdictOf verdictForms)
        `shouldBe` Right [(Met, Nothing), (HeadsUp, Just "What you looked at.")]
  where
    verdictOf (_, form) = eitherDecodeStrict' (encodeUtf8 form) :: Either String ItemVerdict
