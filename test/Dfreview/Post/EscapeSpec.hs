-- | How text a submission wrote is shown in a comment: the same words,
-- with nothing in them that GitHub links or reads as a mention.
module Dfreview.Post.EscapeSpec (spec) where

import Data.Set qualified as Set
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Policy (linkProblems)
import Dfreview.Write.Check (liveMentions)
import Test.Hspec

spec :: Spec
spec = do
  describe "plain" $ do
    it "breaks a www address with a zero-width space, so that GitHub does not link it" $ do
      let shown = plain 120 "Publish the guide on www.example.org"
      linkProblems Set.empty shown `shouldBe` []
      shown `shouldBe` "Publish the guide on www\x200b.example.org"
    it "breaks an email address with a zero-width joiner, so that GitHub neither links it nor reads a mention" $ do
      let shown = plain 400 "Contact dev@example.org for access"
      linkProblems Set.empty shown `shouldBe` []
      liveMentions shown `shouldBe` []
      shown `shouldBe` "Contact dev@\x200d\&example.org for access"
