-- | The start's own decision: a dispatched run is decided again by the rule
-- its trigger had, not as a manual run.
module Dfreview.Trigger.RedecideSpec (spec) where

import Dfreview.Trigger
import Dfreview.Trigger.TestWho (baseWho)
import Dfreview.Types.Run (Mode (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Test.Hspec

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
      `shouldBe` refuse CodeNotReport "The text is not a delivery report." Nothing
    redecide baseWho{whoCouldBeReport = const False} ByReportEdit (Just "reviewer") (Just (100, "A question.")) Review
      `shouldBe` refuse CodeNotReport "The text is not a delivery report." Nothing

  it "starts no run for a report or an edit that the posted review has read, unless that review was given back" $ do
    let decided hash refunded trigger = redecide baseWho{whoState = posted hash refunded} trigger (Just "grantee") (Just (100, "Delivered: repo at v1.")) Review
        -- run 6 posted the review that the comment shows, and run 5 was given back
        posted hash refunded = (emptyState 7){stateReportHash = Just hash, stateLastRun = Just 6, stateRuns = [ran 6 refunded, ran 5 True]}
        ran ident = RunEntry ident (whoNow baseWho) (Just "grantee") ByReport True
        unchanged = refuse CodeUnchanged "The posted review has read the delivery report as it stands now, so no new one was started." Nothing
    map (decided "hash-of-now" False) [ByReport, ByReportEdit] `shouldBe` [unchanged, unchanged]
    -- run 7 was given back, and run 6 is more than seven days older, so that the state has dropped it; the report is the issue's body
    redecide baseWho{whoState = (posted "hash-of-now" False){stateRuns = [ran 7 True]}} ByReport (Just "grantee") Nothing Review `shouldBe` unchanged
    decided "hash-of-now" True ByReportEdit `shouldBe` start ByReportEdit (Just "grantee") True False Nothing
    decided "hash-of-posted" False ByReportEdit `shouldBe` start ByReportEdit (Just "grantee") True False Nothing

  it "decides a listed reviewer's edit of the grantee's report again as an uncharged run" $
    redecide baseWho ByReportEdit (Just "reviewer") Nothing Review
      `shouldBe` withoutComment (start ByReportEdit (Just "reviewer") False False Nothing)

  it "refuses a report edit by an account outside the grant, as the route does" $
    redecide baseWho ByReportEdit (Just "other") Nothing Review
      `shouldBe` refuse CodeNotEligible "An edit by `other`, who is neither the grantee nor a listed reviewer or the milestone's champion, starts nothing." Nothing

  it "refuses a listed reviewer's report edit that names their own comment, with the route's reason" $
    redecide baseWho ByReportEdit (Just "reviewer") (Just (100, "Delivered: repo at v1.")) Review
      `shouldBe` refuse CodeIgnored "An edit by `reviewer`, who is a listed reviewer or the milestone's champion, of a comment outside the grantee set starts no review." Nothing

  it "decides the daily pass by the report hash" $
    redecide baseWho ByDaily Nothing Nothing Review `shouldBe` daily

  it "forces an uncharged measurement whatever the trigger, with no comment" $
    redecide baseWho ByCommand (Just "grantee") Nothing Measure
      `shouldBe` measured ByCommand (Just "grantee")

  it "forces an uncharged measurement for every trigger" $
    [redecide baseWho trigger (Just "grantee") Nothing Measure | trigger <- [minBound .. maxBound]]
      `shouldBe` [measured trigger (Just "grantee") | trigger <- [minBound .. maxBound]]

  it "starts a measurement whatever the issue's facts: not a milestone, closed, or its report already reviewed" $ do
    let reviewedNow = baseWho{whoState = (emptyState 7){stateReportHash = Just (whoReportHash baseWho)}}
    [redecide who ByDaily Nothing Nothing Measure | who <- [baseWho{whoMilestone = False}, baseWho{whoOpen = False}, reviewedNow]]
      `shouldBe` replicate 3 (measured ByDaily Nothing)

  it "says who started a measurement, or only that it is one, and keeps the comment the dispatch names" $ do
    let reasonOf decision = case decision of
          Start request -> Just (requestReason request, requestCommentId request)
          _ -> Nothing
    reasonOf (redecide baseWho ByManual Nothing Nothing Measure) `shouldBe` Just ("Measurement run", Nothing)
    reasonOf (redecide baseWho ByCommand (Just "grader") (Just (42, "/verify")) Measure) `shouldBe` Just ("Measurement run by `grader`", Just 42)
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
          , requestReason = "Daily pass: no posted review has read the delivery report."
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
