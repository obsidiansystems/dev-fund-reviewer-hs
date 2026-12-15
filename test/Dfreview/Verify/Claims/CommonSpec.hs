-- | Shared pieces of claim checking. They decide which run shows that the
-- code builds, where a quote is on a page, which value a pointer names and
-- which path a file claim checks.
module Dfreview.Verify.Claims.CommonSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import Dfreview.Verify.Claims.Common (buildCommand, jsonPointer, normalizePath, quoteSpan)
import Test.Hspec

spec :: Spec
spec = do
  describe "buildCommand" $ do
    it "counts cargo build and the npm build script that the model asks for" $ do
      buildCommand "cargo build --offline --workspace" `shouldBe` True
      buildCommand "npm run 'build'" `shouldBe` True

    it "counts a Daml build in a package folder" $
      buildCommand "cd 'contracts' && dpm build" `shouldBe` True

    it "does not count cargo test as a build" $
      buildCommand "cargo test --offline --workspace -- --show-output" `shouldBe` False

  describe "quoteSpan" $ do
    it "finds a quote across a line break and keeps the page's own spacing" $
      quoteSpan "uses the Widget every day" page `shouldBe` Just "uses the Widget\n  every day"

    it "does not find a quote whose letters differ in case" $
      quoteSpan "uses the widget every day" page `shouldBe` Nothing

  describe "jsonPointer" $ do
    it "reads an item of a list by its index, counted from 0" $
      jsonPointer "/scans/1/svName" scans `shouldBe` Just (String "sv-2")

    it "names nothing past the end of a list" $
      jsonPointer "/scans/2/svName" scans `shouldBe` Nothing

  describe "normalizePath" $ do
    it "reads a path as the tree lists it, without a leading ./ or a trailing slash" $
      normalizePath "./docs/" `shouldBe` Just "docs"

    it "names nothing for the root, for an absolute path or for a path that steps back up" $ do
      normalizePath "./" `shouldBe` Nothing
      normalizePath "../README.md" `shouldBe` Nothing
      normalizePath "/README.md" `shouldBe` Nothing

-- A plain-text page whose lines are wrapped by hand.
page :: Text
page = "Release notes\nThe payments team uses the Widget\n  every day."

scans :: Value
scans = object ["scans" .= [object ["svName" .= ("sv-1" :: Text)], object ["svName" .= ("sv-2" :: Text)]]]
