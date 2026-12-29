-- | The status line of the bot's comment, and the body it sits in.
module Dfreview.Trigger.StatusSpec (spec) where

import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Dfreview.Config (commentMarker)
import Dfreview.Trigger.Status (reviewRunning, reviewerOrChampion, statusLine, statusLineOf, unlinkedLine, whoCanVerify, withStatusLine)
import Dfreview.Types.Run (Mode (..), RunInfo (..), Trigger (..))
import Test.Hspec

at :: Int -> Int -> UTCTime
at hour minute' = UTCTime (fromGregorian 2026 10 28) (fromRational (fromIntegral (hour * 60 + minute') * 60))

run :: Trigger -> Maybe Text -> RunInfo
run trigger starter =
  RunInfo
    { runId = 9
    , runAttempt = 1
    , runAt = at 10 1
    , runTrigger = trigger
    , runMode = Review
    , runStarter = starter
    , runTeamStaff = Just False
    , runForce = False
    , runCharged = False
    , runCommentId = Nothing
    , runLocal = False
    }

spec :: Spec
spec = do
  describe "statusLine" $ do
    it "names the starter, the trigger, the time and the run" $
      statusLine (run ByCommand (Just "reviewer"))
        `shouldBe` "**Status:** Review started by `reviewer` (`/verify`) at 2026-10-28 10:01 UTC, run [9](https://github.com/canton-foundation/canton-dev-fund/actions/runs/9)."

    it "names the daily pass by itself" $
      statusLine (run ByDaily Nothing)
        `shouldBe` "**Status:** Review started by the daily pass at 2026-10-28 10:01 UTC, run [9](https://github.com/canton-foundation/canton-dev-fund/actions/runs/9)."

    it "names a measurement as a measurement" $
      statusLine ((run ByManual (Just "other")){runMode = Measure})
        `shouldBe` "**Status:** Measurement run started by `other` (manual run) at 2026-10-28 10:01 UTC, run [9](https://github.com/canton-foundation/canton-dev-fund/actions/runs/9)."

    it "names a local run as one outside GitHub Actions" $
      statusLine ((run ByReport (Just "grantee")){runLocal = True})
        `shouldBe` "**Status:** Review started by `grantee` (delivery report) at 2026-10-28 10:01 UTC, run 9, a local run outside GitHub Actions."

  describe "unlinkedLine" $ do
    it "says that a report by the account was found and is not linked, who can link it and how, and which list links it to the whole grant, with the login and the command in code" $
      unlinkedLine "outsider" (Just "listed reviewer")
        `shouldBe` "A delivery report by `outsider` was found. This account is not linked to the grant. A listed reviewer can link it and start the review with `/verify @outsider`. \
                   \An entry in `.github/dev-fund-reviewer/grantees.yml` links it for every milestone of the grant whose issue names the merged proposal."

    it "names no /verify when one would not link the account" $
      unlinkedLine "outsider" Nothing
        `shouldBe` "A delivery report by `outsider` was found. This account is not linked to the grant."

  describe "whoCanVerify" $
    it "names the milestone's champion beside a listed reviewer only when one is known" $ do
      whoCanVerify ["champ-one"] `shouldBe` reviewerOrChampion
      whoCanVerify [] `shouldBe` "listed reviewer"

  describe "withStatusLine" $ do
    it "sets the line after the marker and the state line, keeping the report" $
      withStatusLine "New." (commentMarker <> "\nstate\n**Status:** Old.\nReport.")
        `shouldBe` commentMarker <> "\nstate\n**Status:** New.\nReport."

    it "gives a body without the marker one" $
      withStatusLine "New." "Report."
        `shouldBe` commentMarker <> "\nReport.\n**Status:** New."

  describe "statusLineOf" $ do
    it "reads the status line under the marker and the state line" $
      statusLineOf (commentMarker <> "\nstate\n**Status:** New.\nReport.") `shouldBe` "New."

    it "is empty when the body has no status line there" $
      statusLineOf "Report." `shouldBe` ""

  describe "reviewRunning" $
    it "sees the line a review's start writes, and not the line of a run that ended nor a review without one" $
      map (reviewRunning . (commentMarker <>)) ["\nstate\n" <> statusLine (run ByDaily Nothing) <> "\nReport.", "\nstate\n**Status:** Run 9 could not finish.\nReport.", "\nstate\nReport."]
        `shouldBe` [True, False, False]
