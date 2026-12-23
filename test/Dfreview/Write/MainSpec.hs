-- | What the writer writes for a delivery report by an account not linked
-- to the grant, given the issue's comments, or why it writes nothing.
module Dfreview.Write.MainSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Config (commentMarker)
import Dfreview.GitHub (Comment (..))
import Dfreview.State (stateLine)
import Dfreview.Types.State (BotState (..), emptyState)
import Dfreview.Types.Writes (CommentWrite (..))
import Dfreview.Write.Check (checkComment)
import Dfreview.Write.Main (UnlinkedReport (..), unlinkedWrite)
import Test.Hspec

spec :: Spec
spec = describe "unlinkedWrite" $ do
  it "posts the bot comment, with the issue's empty state and the line, when the issue has none" $ do
    written [report] `shouldBe` Right CommentWrite{commentWriteId = Nothing, commentWriteBody = firstBody line}
    checkComment (firstBody line) `shouldBe` Right ()

  it "names no /verify in the line when one would not link the account" $
    unlinkedWrite bot unlinked{unlinkedLinkable = False} []
      `shouldBe` Right CommentWrite{commentWriteId = Nothing, commentWriteBody = firstBody "**Status:** A delivery report by `outsider` was found. This account is not linked to the grant."}

  it "sets the line in place of the status line of a bot comment that holds no review, such as a first run's that could not finish" $
    written [botComment ["**Status:** The latest run (9) could not finish. An earlier review, if any, stays below."], report]
      `shouldBe` Right CommentWrite{commentWriteId = Just 55, commentWriteBody = botBody [line]}

  it "sets the line above a posted review, and keeps the bot comment's state and the review" $
    written [botComment [review], report]
      `shouldBe` Right CommentWrite{commentWriteId = Just 55, commentWriteBody = botBody [line, review]}

  it "writes nothing while the bot comment shows a review running, as the review's end writes the whole comment" $
    written [botComment ["**Status:** Review started by `grantee` (delivery report) at 2026-10-28 10:01 UTC, run 9.", review], report]
      `shouldBe` Left "the bot comment shows a review running"

  it "writes nothing when the bot comment already shows the line, as after a second report or an edit by the account" $
    written [botComment [line, review], report] `shouldBe` Left "the bot comment already shows the status line"

  it "writes nothing when the line would make a posted review longer than GitHub takes, so that the review stays whole" $ do
    -- a posted review of about 63,900 characters, which the writer takes; with the line it is over 64,000
    let long = [review, T.replicate 63_800 "x"]
    checkComment (botBody long) `shouldBe` Right ()
    written [botComment long, report] `shouldBe` Left "the bot comment has no room for the status line"
  where
    line =
      "**Status:** A delivery report by `outsider` was found. This account is not linked to the grant. \
      \A listed reviewer can link it and start the review with `/verify @outsider`."
    review = "## Milestone review: Milestone 1"
    written = unlinkedWrite bot unlinked
    bot = "dev-fund-reviewer[bot]"
    unlinked = UnlinkedReport{unlinkedIssue = 7, unlinkedLogin = "outsider", unlinkedLinkable = True}
    report = comment 60 "outsider" "Milestone 1 is delivered: https://github.com/acme/widget/releases/tag/v1.0.0"
    firstBody status = T.intercalate "\n" [commentMarker, stateLine (emptyState 7), status]
    botComment below = comment 55 bot (botBody below)
    botBody below = T.intercalate "\n" (commentMarker : stateLine (emptyState 7){stateLinked = ["linked"]} : below)

-- | A comment on issue 7.
comment :: Int -> Text -> Text -> Comment
comment ident author body =
  Comment
    { commentId = ident
    , commentAuthor = author
    , commentBody = body
    , commentCreatedAt = posted
    , commentUpdatedAt = posted
    , commentUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/7#issuecomment-" <> T.pack (show ident)
    , commentNodeId = ""
    }
  where
    posted = UTCTime (fromGregorian 2026 10 28) 36000
