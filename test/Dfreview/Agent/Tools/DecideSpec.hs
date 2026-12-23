-- | What the decision tools tell the model about the claims it may record.
module Dfreview.Agent.Tools.DecideSpec (spec) where

import Data.Aeson (eitherDecodeStrict')
import Data.List (sort)
import Data.Text.Encoding (encodeUtf8)
import Dfreview.Agent.Tools.Decide (claimForms)
import Dfreview.Types.Claim (ClaimInput, claimType)
import Test.Hspec

spec :: Spec
spec = do
  describe "claimForms" $ do
    it "shows the model, for every kind of claim, a form that code reads as that claim" $
      fmap (sort . map claimType) (traverse claimOf claimForms)
        `shouldBe` Right
          [ "CODE_CHECK"
          , "FILE_AT_REF"
          , "NAME_AT_REF"
          , "NOT_VERIFIABLE"
          , "PACKAGE_AT_DATE"
          , "RELEASE_AT_DATE"
          , "REPORT_TEXT"
          , "RUN_LINES"
          , "RUN_RESULT"
          , "SCAN_FACT"
          , "SPEC_TEXT"
          , "TEXT_AT_REF"
          , "URL_TEXT"
          ]
  where
    claimOf (_, form) = eitherDecodeStrict' (encodeUtf8 form) :: Either String ClaimInput
