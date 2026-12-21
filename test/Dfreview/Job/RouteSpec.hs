-- | What the routing job leaves for the workflow's other jobs.
module Dfreview.Job.RouteSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Dfreview.Artifact (outputLine)
import Dfreview.Job.Route (outputJson)
import Test.Hspec

spec :: Spec
spec = do
  describe "outputJson" $ do
    it "writes a review to dispatch on one line, which a job output must be" $
      outputLine "runs" (outputJson [run]) `shouldBe` Right ("runs=" <> outputJson [run] <> "\n")
    it "writes an empty list too, so the workflow's condition sees it" $
      outputJson [] `shouldBe` "[]"

run :: Value
run =
  object
    [ "issue" .= (554 :: Int)
    , "trigger" .= ("report" :: Text)
    , "actor" .= ("a-grantee" :: Text)
    , "comment_id" .= (5052988455 :: Int)
    , "mode" .= ("review" :: Text)
    ]
