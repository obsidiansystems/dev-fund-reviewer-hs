-- | The start's own decision: a dispatched run is decided again by the rule
-- its trigger had, not as a manual run.
module Dfreview.Trigger.RedecideSpec (spec) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Dfreview.Trigger
import Dfreview.Types.People (Capacity (..))
import Dfreview.Types.Run (Mode (..), Trigger (..))
import Dfreview.Types.State (emptyState)
import Test.Hspec

now :: UTCTime
now = UTCTime (fromGregorian 2026 10 28) (fromRational (12 * 3600))

logins :: [(Text, Capacity)]
logins =
  [ ("grantee", AsGrantee)
  , ("reviewer", AsReviewer)
  , ("staff", AsReviewer)
  , ("other", AsOther)
  ]

baseWho :: Who
baseWho =
  Who
    { whoIssue = 7
    , whoMilestone = True
    , whoExcluded = False
    , whoOpen = True
    , whoCapacity = \login -> fromMaybe AsOther (lookup (T.toLower login) logins)
    , whoTeamStaff = (== "staff")
    , whoReported = True
    , whoPostedReport = (`elem` ["grantee", "other"])
    , whoCouldBeReport = const True
    , whoBodyCouldBeReport = const True
    , whoReportHash = "hash-of-now"
    , whoState = emptyState 7
    , whoNow = now
    , whoRunsPerDay = 3
    , whoBotLogin = "dev-fund-reviewer[bot]"
    , whoStartLabel = "review"
    }

spec :: Spec
spec = describe "redecide" $ do
  it "decides the command's own comment again" $
    redecide baseWho ByCommand (Just "reviewer") (Just (100, "/verify")) Review
      `shouldBe` start ByCommand (Just "reviewer") False True (Just Eyes)

  it "refuses a command that names no /verify comment of its starter" $ do
    let refused = refuse CodeIgnored "The run names no `/verify` comment of its starter." Nothing
    redecide baseWho ByCommand (Just "reviewer") Nothing Review `shouldBe` refused
    redecide baseWho ByCommand (Just "reviewer") (Just (100, "A report.")) Review `shouldBe` refused

  it "refuses a label, a report and a report edit of a run that names no starter" $
    map (\trigger -> redecide baseWho trigger Nothing Nothing Review) [ByLabel, ByReport, ByReportEdit]
      `shouldBe` replicate 3 (refuse CodeIgnored "The run names no starter." Nothing)

  it "links the names a command decides again" $
    redecide baseWho ByCommand (Just "reviewer") (Just (100, "/verify @other")) Review
      `shouldBe` said "`/verify` by `reviewer`. Linked to the grant: `other`." ["other"] (start ByCommand (Just "reviewer") False True (Just Eyes))

  it "decides a label and a manual dispatch by the same rules" $ do
    redecide baseWho ByLabel (Just "reviewer") Nothing Review
      `shouldBe` start ByLabel (Just "reviewer") False True Nothing
    redecide baseWho ByManual (Just "grantee") Nothing Review
      `shouldBe` start ByManual (Just "grantee") True False Nothing

  it "decides a report and a report edit again, and refuses a comment that is not a report" $ do
    redecide baseWho ByReport (Just "grantee") (Just (100, "Delivered: repo at v1.")) Review
      `shouldBe` start ByReport (Just "grantee") True False Nothing
    redecide baseWho ByReportEdit (Just "grantee") (Just (100, "Delivered: repo at v1.")) Review
      `shouldBe` start ByReportEdit (Just "grantee") True False Nothing
    redecide baseWho{whoCouldBeReport = const False} ByReport (Just "grantee") (Just (100, "A question.")) Review
      `shouldBe` refuse CodeNotReport "The comment is not a delivery report." Nothing
    redecide baseWho{whoCouldBeReport = const False} ByReportEdit (Just "reviewer") (Just (100, "A question.")) Review
      `shouldBe` refuse CodeNotReport "The comment is not a delivery report." Nothing

  it "decides a listed reviewer's edit of the grantee's report again as an uncharged run" $
    redecide baseWho ByReportEdit (Just "reviewer") Nothing Review
      `shouldBe` withoutComment (start ByReportEdit (Just "reviewer") False False Nothing)

  it "refuses a report edit by an account outside the grant, as the route does" $
    redecide baseWho ByReportEdit (Just "other") Nothing Review
      `shouldBe` refuse CodeNotEligible "An edit by `other`, who is neither the grantee nor a listed reviewer, starts nothing." Nothing

  it "refuses a listed reviewer's report edit that names their own comment, with the route's reason" $
    redecide baseWho ByReportEdit (Just "reviewer") (Just (100, "Delivered: repo at v1.")) Review
      `shouldBe` refuse CodeIgnored "An edit by `reviewer`, who is a listed reviewer, of a comment outside the grantee set starts no review." Nothing

  it "decides the daily pass by the report hash" $
    redecide baseWho ByDaily Nothing Nothing Review `shouldBe` daily

  it "forces an uncharged measurement whatever the trigger, with no comment" $
    redecide baseWho ByCommand (Just "grantee") Nothing Measure
      `shouldBe` measured ByCommand (Just "grantee")
  where
    refuse code reason reaction = No (Refusal code reason reaction)
    said reason links base = case base of
      Start request -> Start request{requestReason = reason, requestLink = links}
      _ -> base
    withoutComment base = case base of
      Start request -> Start request{requestCommentId = Nothing}
      _ -> base
    start trigger starter charged force reaction =
      Start
        StartRequest
          { requestTrigger = trigger
          , requestStarter = starter
          , requestCharged = charged
          , requestForce = force
          , requestCommentId = if trigger == ByReport || trigger == ByReportEdit || trigger == ByCommand then Just 100 else Nothing
          , requestLink = []
          , requestReaction = reaction
          , requestMode = Review
          , requestReason = reasonOfTrigger trigger starter
          }
    reasonOfTrigger trigger starter = case (trigger, starter) of
      (ByCommand, Just who') -> "`/verify` by `" <> who' <> "`."
      (ByLabel, Just who') -> "Start label added by `" <> who' <> "`."
      (ByReport, Just who') -> "Delivery report posted by `" <> who' <> "`."
      (ByReportEdit, Just who') -> "Delivery report edited by `" <> who' <> "`."
      (ByManual, Just who') -> "Manual run by `" <> who' <> "`"
      _ -> "Daily pass: the delivery report changed."
    daily =
      Start
        StartRequest
          { requestTrigger = ByDaily
          , requestStarter = Nothing
          , requestCharged = False
          , requestForce = False
          , requestCommentId = Nothing
          , requestLink = []
          , requestReaction = Nothing
          , requestMode = Review
          , requestReason = "Daily pass: the delivery report changed."
          }
    measured trigger starter =
      Start
        StartRequest
          { requestTrigger = trigger
          , requestStarter = starter
          , requestCharged = False
          , requestForce = True
          , requestCommentId = Nothing
          , requestLink = []
          , requestReaction = Nothing
          , requestMode = Measure
          , requestReason = "Measurement run" <> maybe "" (\name -> " by `" <> name <> "`") starter
          }
