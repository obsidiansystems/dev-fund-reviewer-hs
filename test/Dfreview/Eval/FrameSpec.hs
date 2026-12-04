module Dfreview.Eval.FrameSpec (spec) where

import Data.Time (UTCTime)
import Dfreview.Eval.Frame
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Frame" $ do
  it "reads an ISO time with Z" $
    parseInstant "2026-06-30T13:03:42Z" `shouldBe` Just (read "2026-06-30 13:03:42 UTC" :: UTCTime)

  it "reads an ISO time with an offset" $
    parseInstant "2026-06-30T13:03:42-04:00" `shouldBe` Just (read "2026-06-30 17:03:42 UTC" :: UTCTime)

  it "refuses a time without an offset" $ do
    parseInstant "2026-06-30T13:03:42" `shouldBe` (Nothing :: Maybe UTCTime)
    parseInstant "not a time" `shouldBe` (Nothing :: Maybe UTCTime)

  it "reads a day as UTC midnight" $
    parseDay "2026-10-28" `shouldBe` Just (read "2026-10-28 00:00:00 UTC" :: UTCTime)
