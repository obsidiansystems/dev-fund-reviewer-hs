-- | What a consumer notices of 'Dfreview.Checks.Delivered': what the
-- report cites, and which citation the review delivers.
module Dfreview.Checks.DeliveredSpec (spec) where

import Data.Aeson (eitherDecode)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Dfreview.Checks.Delivered (CitedRef (..), ResolvedRef (..), chooseRef, citedRefs, suiteBeforeReport, whyGuessed)
import Test.Hspec (Spec, describe, it, shouldBe, shouldSatisfy)

-- | A test time, or the epoch-like fallback when the text is not one.
at :: Text -> UTCTime
at text = fromMaybe (UTCTime (fromGregorian 2000 1 1) 0) (iso8601ParseM (T.unpack text))

spec :: Spec
spec = do
  describe "citedRefs" $ do
    it "takes a release tag from a release link and a version from the text" $ do
      let refs = citedRefs ["https://github.com/acme/sdk/releases/tag/v1.2.0"] "Released v1.3.0 today."
      map citedRefName refs `shouldBe` ["v1.2.0", "v1.3.0"]

    it "takes a version from a tree link" $ do
      let refs = citedRefs ["https://github.com/acme/sdk/tree/v1.2.3"] ""
      map citedRefName refs `shouldBe` ["v1.2.3"]

    it "takes a sha from a commit link and from a blob link" $ do
      let refs =
            citedRefs
              [ "https://github.com/acme/sdk/commit/abc0123456789abcdef0123456789abcdef01234"
              , "https://github.com/acme/sdk/blob/def0123456789/src/Main.hs"
              ]
              ""
      map citedRefName refs
        `shouldBe` ["abc0123456789abcdef0123456789abcdef01234", "def0123456789"]

    it "keeps the first spelling of a ref named twice" $ do
      let refs =
            citedRefs
              ["https://github.com/acme/sdk/releases/tag/v1.2.0", "https://github.com/acme/sdk/tree/v1.2.0"]
              ""
      map citedRefName refs `shouldBe` ["v1.2.0"]

    it "leaves out a version that is part of an address, a package or a file name" $ do
      let refs = citedRefs [] "See https://example.com/v1.2.3 and @acme/pkg@v1.2.3 and file v1.2.3.tar.gz."
      map citedRefName refs `shouldBe` []

  describe "chooseRef" $ do
    it "takes the newest citation whose commit was made by the report" $ do
      let older = pick "v1.0.0" "aaa" (at "2026-01-01T00:00:00Z")
          newer = pick "v1.2.0" "bbb" (at "2026-01-03T00:00:00Z")
          after = pick "v1.4.0" "ccc" (at "2026-01-10T00:00:00Z")
          chosen = chooseRef (at "2026-01-05T00:00:00Z") [newer, after, older]
      fmap (citedRefName . resolvedCited) chosen `shouldBe` Just "v1.2.0"

    it "takes nothing when every citation was made after the report" $
      chooseRef (at "2026-01-05T00:00:00Z") [pick "v1.4.0" "ccc" (at "2026-01-10T00:00:00Z")] `shouldBe` Nothing

  describe "whyGuessed" $ do
    let cited = [CitedRef "v1.4.0" "tag v1.4.0"]

    it "says when the report names no tag or commit" $
      whyGuessed "acme/sdk" [] [] `shouldSatisfy` T.isInfixOf "names no tag or commit"

    it "says when the repository has none of the tags or commits the report names" $
      whyGuessed "acme/sdk" cited [] `shouldBe` "The delivery report names tag v1.4.0, but acme/sdk has no such tag or commit."

    it "says when the named commit was made after the report" $
      whyGuessed "acme/sdk" cited [pick "v1.4.0" "ccc" (at "2026-01-10T00:00:00Z")]
        `shouldBe` "The delivery report names tag v1.4.0, but the commit there was made after the report."

  describe "suiteBeforeReport" $ do
    it "finds a check suite in GitHub's answer that was created by the time of the report" $
      fmap (suiteBeforeReport (at "2026-01-05T00:00:00Z")) (eitherDecode suites) `shouldBe` Right True

    it "finds none when every check suite was created after the report" $
      fmap (suiteBeforeReport (at "2026-01-02T00:00:00Z")) (eitherDecode suites) `shouldBe` Right False
  where
    pick name sha when' =
      ResolvedRef (CitedRef name ("tag " <> name)) sha when'
    suites =
      "{\"total_count\": 1, \"check_suites\": [{\"id\": 31962558744, \"head_branch\": \"main\", \"head_sha\": \"abc0123456789abcdef0123456789abcdef01234\", \"status\": \"completed\", \"conclusion\": \"success\", \"created_at\": \"2026-01-03T00:00:00Z\", \"updated_at\": \"2026-01-03T00:04:12Z\"}]}"
