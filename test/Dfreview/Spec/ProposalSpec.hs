module Dfreview.Spec.ProposalSpec (spec) where

import Data.Time (UTCTime)
import Dfreview.Spec.Proposal (commitsPath, withoutCommit)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Spec.Proposal" $ do
  describe "commitsPath" $ do
    it "asks for the newest commit of a path at or before the cutoff, in whole seconds" $
      commitsPath "proposals/acme.md" (Just (read "2026-06-30 13:03:42.75 UTC" :: UTCTime))
        `shouldBe` "repos/canton-foundation/canton-dev-fund/commits?path=proposals/acme.md&until=2026-06-30T13%3A03%3A42Z&per_page=1"

    it "asks for the newest commit of a path without a cutoff, and escapes a space but keeps a slash" $
      commitsPath "proposals/acme labs.md" Nothing
        `shouldBe` "repos/canton-foundation/canton-dev-fund/commits?path=proposals/acme%20labs.md&per_page=1"

  describe "withoutCommit" $
    it "reads the default branch without a cutoff, and nothing with one, saying why" $
      map (`withoutCommit` "proposals/acme.md") [Nothing, Just (read "2026-06-30 13:03:42 UTC")]
        `shouldBe` [Right "HEAD", Left "no commit of proposals/acme.md is at or before the cutoff"]
