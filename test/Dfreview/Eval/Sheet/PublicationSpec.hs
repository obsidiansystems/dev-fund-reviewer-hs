module Dfreview.Eval.Sheet.PublicationSpec (spec) where

import Dfreview.Eval.Sheet (GraderVerdict (..), step1Hash)
import Dfreview.Eval.Sheet.Publication
import Dfreview.Eval.TestSheet (sheet)
import Dfreview.GitHub (Comment (..))
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Eval.Sheet.Publication" $ do
  describe "publicationOf" $ do
    let step1 = sheet (Just GraderMet) Nothing
        hash = step1Hash step1
        url = "https://github.com/example/repo/issues/1#issuecomment-1"
        comment =
          Comment
            { commentId = 1
            , commentAuthor = "grader"
            , commentBody = "Step 1 of issue 7: " <> hash
            , commentCreatedAt = read "2026-11-30 00:00:00 UTC"
            , commentUpdatedAt = read "2026-11-30 01:00:00 UTC"
            , commentUrl = url
            , commentNodeId = ""
            }
    it "takes the comment's last edit as the time the hash was public" $
      publicationOf step1 url comment `shouldBe` Right Publication{publicationUrl = url, publicationAt = read "2026-11-30 01:00:00 UTC"}

    it "takes the time the comment was posted when it was never edited" $
      publicationAt <$> publicationOf step1 url comment{commentUpdatedAt = commentCreatedAt comment}
        `shouldBe` Right (read "2026-11-30 00:00:00 UTC")

    it "refuses a comment without step 1's hash" $
      publicationOf step1 url comment{commentBody = "Step 1 of issue 7 is done."}
        `shouldBe` Left ("the comment " <> url <> " does not hold " <> hash <> ", the sha256 of step 1 of 7: post it there first")

    it "refuses a comment that GitHub gives at another address" $
      publicationOf step1 url comment{commentUrl = "https://github.com/example/repo/issues/2#issuecomment-1"}
        `shouldBe` Left ("GitHub gives the comment at https://github.com/example/repo/issues/2#issuecomment-1, not at " <> url <> ": give the comment's own address")

  describe "holdsHash" $ do
    let hash = "0123456789abcdef"
    it "finds the hash in either case, between punctuation or backquotes" $
      map (holdsHash hash) ["hash: 0123456789ABCDEF.", "`0123456789abcdef`", "(0123456789abcdef)"] `shouldBe` [True, True, True]

    it "does not find the hash as a part of a longer run of hex digits" $
      map (holdsHash hash) ["0123456789abcdef0", "a0123456789abcdef", "nothing here"] `shouldBe` [False, False, False]

  describe "commentPath" $ do
    it "reads the API path of a comment's address on an issue or a pull request" $
      map commentPath ["https://github.com/example/repo/pull/3#issuecomment-42", "https://github.com/example/repo/issues/3#issuecomment-43"]
        `shouldBe` [Just "repos/example/repo/issues/comments/42", Just "repos/example/repo/issues/comments/43"]

    it "reads no path of an address that is not a comment's on GitHub" $
      map commentPath ["https://github.com/example/repo/issues/3", "https://gitlab.com/example/repo/-/issues/3#note_1"] `shouldBe` [Nothing, Nothing]
