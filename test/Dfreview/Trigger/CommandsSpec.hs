-- | The readers of the bot's command lines: @/wrong@ marks and @/verify@
-- requests, as the routing reads them before it reads an issue.
module Dfreview.Trigger.CommandsSpec (spec) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Dfreview.Trigger (Mark (..), Who (..), isMarkLine, isVerifyLine, markLine, verifyNamed)
import Dfreview.Types.People (Capacity (..))
import Dfreview.Types.State (emptyState)
import Test.Hspec

now :: UTCTime
now = UTCTime (fromGregorian 2026 10 28) (fromRational (12 * 3600))

logins :: [(Text, Capacity)]
logins = [("grantee", AsGrantee), ("reviewer", AsReviewer), ("staff", AsReviewer)]

baseWho :: Who
baseWho =
  Who
    { whoIssue = 7
    , whoMilestone = True
    , whoExcluded = False
    , whoOpen = True
    , whoCapacity = \login -> fromMaybe AsOther (lookup (lowerText login) logins)
    , whoTeamStaff = (== "staff")
    , whoReported = True
    , whoPostedReport = const False
    , whoCouldBeReport = const False
    , whoBodyCouldBeReport = const False
    , whoReportHash = ""
    , whoState = emptyState 7
    , whoNow = now
    , whoRunsPerDay = 3
    , whoBotLogin = "dev-fund-reviewer[bot]"
    , whoStartLabel = "review"
    }
  where
    lowerText = T.toLower

spec :: Spec
spec = do
  describe "isMarkLine" $ do
    it "takes a six-hex line id or a criterion label, in any case" $ do
      isMarkLine "/wrong a1b2c3 the commit is wrong" `shouldBe` True
      isMarkLine "/wrong #`A2`" `shouldBe` True
      isMarkLine "/wrong D1: not done" `shouldBe` True

    it "reads only the first line" $ do
      isMarkLine "A report.\n/wrong a1b2c3" `shouldBe` False
      isMarkLine "/wrong" `shouldBe` False

  describe "markLine" $ do
    it "keeps a line id in lower case and a criterion label in upper case" $ do
      markLine baseWho "reviewer" "/wrong A1B2C3 reason" `shouldBe` Just (Mark "a1b2c3" "reviewer" True)
      markLine baseWho "reviewer" "/wrong a2 reason" `shouldBe` Just (Mark "A2" "reviewer" True)

    it "counts a listed reviewer's mark, but not one of the bot's own team" $ do
      markLine baseWho "reviewer" "/wrong a1b2c3" `shouldBe` Just (Mark "a1b2c3" "reviewer" True)
      markLine baseWho "staff" "/wrong a1b2c3" `shouldBe` Just (Mark "a1b2c3" "staff" False)
      markLine baseWho "grantee" "/wrong a1b2c3" `shouldBe` Just (Mark "a1b2c3" "grantee" False)

    it "is Nothing for a line that is not a mark" $
      markLine baseWho "reviewer" "not a mark" `shouldBe` Nothing

  describe "verifyNamed" $ do
    it "names the logins a command lists, in its order" $ do
      verifyNamed "/verify @alice @bob" `shouldBe` Just ["alice", "bob"]
      verifyNamed "/verify @alice, @bob" `shouldBe` Just ["alice", "bob"]

    it "a bare command names nobody" $
      verifyNamed "/verify" `shouldBe` Just []

    it "is Nothing for a line that is not a command" $ do
      verifyNamed "/verify me" `shouldBe` Nothing
      verifyNamed "/verify @alice and @bob" `shouldBe` Nothing

  describe "isVerifyLine" $ do
    it "takes a bare command and one with names" $ do
      isVerifyLine "/verify" `shouldBe` True
      isVerifyLine "/verify @alice" `shouldBe` True
      isVerifyLine "please /verify" `shouldBe` False
