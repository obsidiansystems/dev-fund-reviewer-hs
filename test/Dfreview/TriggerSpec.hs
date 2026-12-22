-- | The decision matrix of 'Dfreview.Trigger.decide', row by row, on pure
-- inputs; the status line; and the daily pass's decision.
module Dfreview.TriggerSpec (spec) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Dfreview.Trigger
import Dfreview.Types.People (Capacity (..))
import Dfreview.Types.Run (Mode (..), Trigger (..))
import Dfreview.Types.State (BotState (..), RunEntry (..), emptyState)
import Test.Hspec

-- The clock and the issue --------------------------------------------------

at :: Int -> Int -> UTCTime
at hour minute' = UTCTime (day 2026 10 28) (fromRational (fromIntegral (hour * 60 + minute') * 60))
  where
    day y m d = fromGregorian y m d

now :: UTCTime
now = at 12 0

-- Who is who on the issue --------------------------------------------------

-- The logins of one milestone issue: the grantee and one reviewer.
logins :: [(Text, Capacity)]
logins =
  [ ("grantee", AsGrantee)
  , ("reviewer", AsReviewer)
  , ("staff", AsReviewer) -- a listed reviewer of the bot's own team
  , ("other", AsOther)
  ]

-- | The facts of an open milestone issue with a report of the grantee set.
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

-- | A comment the event carries.
comment :: Text -> Text -> Text -> Event
comment _author body login = CommentCreated 7 100 body (Sender login False)

-- The matrix ---------------------------------------------------------------

spec :: Spec
spec = do
  describe "decide" $ do
    it "starts nothing for a bot sender" $ do
      let event = CommentCreated 7 100 "A report." (Sender "someone[bot]" False)
      decide baseWho event `shouldBe` refuse CodeBot "Events from bot accounts start nothing (`someone[bot]`)." Nothing

    it "marks a line wrong, and the mark of a listed reviewer outside the teams counts" $ do
      decide baseWho (comment "reviewer" "/wrong a1b2c3 the commit is wrong" "reviewer")
        `shouldBe` Marked (Mark "a1b2c3" "reviewer" True)
      decide baseWho (comment "grantee" "/wrong a1b2c3" "grantee")
        `shouldBe` Marked (Mark "a1b2c3" "grantee" False)
      decide baseWho (comment "staff" "/wrong A2" "staff")
        `shouldBe` Marked (Mark "A2" "staff" False)

    it "takes a /verify by an outsider as not eligible" $
      decide baseWho (comment "other" "/verify" "other")
        `shouldBe` refuse CodeNotEligible "`/verify` by `other`, who is neither the grantee nor a listed reviewer, starts nothing." Nothing

    it "refuses a grantee's /verify on a closed issue" $ do
      let who = baseWho{whoOpen = False}
      decide who (comment "grantee" "/verify" "grantee")
        `shouldBe` refuse CodeClosed "The issue is closed. The grantee can start a review only on an open issue." Nothing

    it "refuses a grantee's /verify with no report of the grantee set, confused" $ do
      let who = baseWho{whoReported = False}
          reason =
            "`/verify` by `grantee`, who is in the grantee set, starts no review: \
            \no delivery report of the grantee set is on this issue yet. The report starts the review once it is posted."
      decide who (comment "grantee" "/verify" "grantee")
        `shouldBe` refuse CodeNoReport reason (Just Confused)

    it "starts a reviewer's /verify uncharged and forced, with the eyes" $ do
      decide baseWho (comment "reviewer" "/verify" "reviewer")
        `shouldBe` start ByCommand (Just "reviewer") False True (Just Eyes)

    it "links the report authors outside the grant that a reviewer's /verify names, each once, and no one else" $ do
      decide baseWho (comment "reviewer" "/verify @grantee @Other @stranger @other" "reviewer")
        `shouldBe` said
          "`/verify` by `reviewer`. Linked to the grant: `other`. Not linked, as the review would read no delivery report of theirs on this issue: `stranger`."
          ["other"]
          (start ByCommand (Just "reviewer") False True (Just Eyes))
      decide baseWho (comment "reviewer" "/verify @stranger" "reviewer")
        `shouldBe` said
          "`/verify` by `reviewer`. Not linked, as the review would read no delivery report of theirs on this issue: `stranger`."
          []
          (start ByCommand (Just "reviewer") False True (Just Eyes))

    it "links no listed reviewer and no grantee, whatever they posted" $
      decide baseWho{whoPostedReport = const True} (comment "reviewer" "/verify @staff @grantee" "reviewer")
        `shouldBe` start ByCommand (Just "reviewer") False True (Just Eyes)

    it "starts a grantee's /verify charged, unforced, and links nobody it names" $ do
      decide baseWho (comment "grantee" "/verify" "grantee")
        `shouldBe` start ByCommand (Just "grantee") True False (Just Eyes)
      decide baseWho (comment "grantee" "/verify @other" "grantee")
        `shouldBe` start ByCommand (Just "grantee") True False (Just Eyes)

    it "refuses the third charged run of the day with the quota sentence, and a refunded run does not count" $ do
      let charged = RunEntry 1 (at 9 0) (Just "grantee") ByCommand True False
          refunded = RunEntry 2 (at 10 0) (Just "grantee") ByReport True True
          who = baseWho{whoState = (emptyState 7){stateRuns = [charged, refunded]}}
      decide who (comment "grantee" "/verify" "grantee") `shouldBe` start ByCommand (Just "grantee") True False (Just Eyes)
      let third = RunEntry 3 (at 11 0) (Just "grantee") ByReport True False
          fourth = RunEntry 4 (at 11 30) (Just "grantee") ByReport True False
          full = who{whoState = (emptyState 7){stateRuns = [charged, refunded, third, fourth]}}
      decide full (comment "grantee" "/verify" "grantee")
        `shouldBe` refuse CodeQuota quota (Just Confused)
      quota
        `shouldBe` "Run limit reached: 3 runs a day per milestone (UTC). The daily pass picks up later changes, and a listed reviewer can run `/verify`."

    it "counts no run of another day against the limit" $ do
      let yesterday = RunEntry 1 (UTCTime (fromGregorian 2026 10 27) 0) (Just "grantee") ByCommand True False
          who = baseWho{whoState = (emptyState 7){stateRuns = [yesterday, yesterday, yesterday]}}
      decide who (comment "grantee" "/verify" "grantee") `shouldBe` start ByCommand (Just "grantee") True False (Just Eyes)

    it "starts a charged run for a report the grantee posts, and refuses one on a closed issue" $ do
      decide baseWho (comment "grantee" "Delivered: repo at v1." "grantee")
        `shouldBe` said "Delivery report posted by `grantee`." [] (start ByReport (Just "grantee") True False Nothing)
      decide baseWho{whoOpen = False} (comment "grantee" "Delivered: repo at v1." "grantee")
        `shouldBe` refuse CodeClosed "The issue is closed. The grantee can start a review only on an open issue." Nothing

    it "names the account of a report by someone outside the grant as not linked" $
      decide baseWho (comment "other" "Delivered: repo at v1." "other")
        `shouldBe` refuse CodeUnlinked unlinked Nothing

    it "names no /verify for a report that the review would not read once its account is linked" $
      decide baseWho{whoPostedReport = const False} (comment "other" "Delivered: repo at v1." "other")
        `shouldBe` refuse CodeUnlinked "A delivery report by `other` was found. This account is not linked to the grant." Nothing

    it "skips an edit that changed nothing the review reads" $ do
      decide baseWho (CommentEdited 7 100 "The same text." (Sender "grantee" False) "grantee" False)
        `shouldBe` refuse CodeNoChange "The edit changed nothing the review reads." Nothing
      decide baseWho (IssueEdited 7 "The same text." (Sender "grantee" False) "grantee" False)
        `shouldBe` refuse CodeNoChange "The edit changed nothing the review reads." Nothing

    it "starts a charged run for a report the grantee edited, when the text changed, and refuses one on a closed issue" $ do
      decide baseWho (CommentEdited 7 100 "The new text." (Sender "grantee" False) "grantee" True)
        `shouldBe` said "Delivery report edited by `grantee`." [] (start ByReportEdit (Just "grantee") True False Nothing)
      decide baseWho{whoOpen = False} (CommentEdited 7 100 "The new text." (Sender "grantee" False) "grantee" True)
        `shouldBe` refuse CodeClosed "The issue is closed. The grantee can start a review only on an open issue." Nothing

    it "starts an uncharged run for a report a listed reviewer edited, on a closed issue too" $ do
      decide baseWho (CommentEdited 7 100 "The new text." (Sender "reviewer" False) "grantee" True)
        `shouldBe` said "Delivery report edited by `reviewer`." [] (start ByReportEdit (Just "reviewer") False False Nothing)
      decide baseWho{whoOpen = False} (IssueEdited 7 "Delivered: repo at v1." (Sender "reviewer" False) "grantee" True)
        `shouldBe` withoutComment (said "Delivery report edited by `reviewer`." [] (start ByReportEdit (Just "reviewer") False False Nothing))

    it "starts nothing for a reviewer's edit of their own comment, for a reviewer answers a report" $
      decide baseWho (CommentEdited 7 100 "The new text." (Sender "reviewer" False) "reviewer" True)
        `shouldBe` refuse CodeIgnored "An edit by `reviewer`, who is a listed reviewer, of a comment outside the grantee set starts no review." Nothing

    it "starts nothing for a reviewer's edit of an issue body that someone outside the grantee set wrote" $
      decide baseWho (IssueEdited 7 "Delivered: repo at v1." (Sender "reviewer" False) "other" True)
        `shouldBe` refuse CodeIgnored "An edit by `reviewer`, who is a listed reviewer, of an issue body outside the grantee set starts no review." Nothing

    it "starts nothing for an edit of the grantee's report by an account outside the grant, and names who made it" $
      decide baseWho (CommentEdited 7 100 "The new text." (Sender "other" False) "grantee" True)
        `shouldBe` refuse CodeNotEligible "An edit by `other`, who is neither the grantee nor a listed reviewer, starts nothing." Nothing

    it "refuses any other edit of a text outside the grantee set as that text, naming who wrote it" $ do
      decide baseWho (CommentEdited 7 100 "The new text." (Sender "grantee" False) "other" True)
        `shouldBe` refuse CodeUnlinked unlinked Nothing
      decide baseWho (CommentEdited 7 100 "The new text." (Sender "stranger" False) "other" True)
        `shouldBe` refuse CodeUnlinked unlinked Nothing
      decide baseWho (IssueEdited 7 "Delivered: repo at v1." (Sender "grantee" False) "reviewer" True)
        `shouldBe` refuse CodeIgnored "A delivery report by `reviewer`, who is a listed reviewer, starts no review." Nothing

    it "takes a report the issue body carries when the issue is opened" $
      decide baseWho (IssueOpened 7 "Delivered: repo at v1." (Sender "grantee" False))
        `shouldBe` withoutComment (said "Delivery report posted by `grantee`." [] (start ByReport (Just "grantee") True False Nothing))

    it "starts nothing for a reviewer's report, for a reviewer answers a report" $
      decide baseWho (comment "reviewer" "Delivered: repo at v1." "reviewer")
        `shouldBe` refuse CodeIgnored "A delivery report by `reviewer`, who is a listed reviewer, starts no review." Nothing

    it "refuses a comment that is not a delivery report" $ do
      let who = baseWho{whoCouldBeReport = const False}
      decide who (comment "grantee" "Just a question." "grantee")
        `shouldBe` refuse CodeNotReport "The comment is not a delivery report." Nothing

    it "reads an issue body by the body's report test, and a comment by the comment's" $ do
      decide baseWho{whoCouldBeReport = const False} (IssueOpened 7 "Delivered: repo at v1." (Sender "grantee" False))
        `shouldBe` withoutComment (said "Delivery report posted by `grantee`." [] (start ByReport (Just "grantee") True False Nothing))
      decide baseWho{whoBodyCouldBeReport = const False} (comment "grantee" "Delivered: repo at v1." "grantee")
        `shouldBe` said "Delivery report posted by `grantee`." [] (start ByReport (Just "grantee") True False Nothing)
      decide baseWho{whoBodyCouldBeReport = const False} (IssueEdited 7 "The new text." (Sender "grantee" False) "grantee" True)
        `shouldBe` refuse CodeNotReport "The comment is not a delivery report." Nothing
      decide baseWho{whoCouldBeReport = const False} (CommentEdited 7 100 "The new text." (Sender "grantee" False) "grantee" True)
        `shouldBe` refuse CodeNotReport "The comment is not a delivery report." Nothing

    it "reads no report on an issue that is no milestone issue" $ do
      let grantee = Sender "grantee" False
          events =
            [ comment "grantee" "The text." "grantee"
            , CommentEdited 7 100 "The text." grantee "grantee" False
            , IssueOpened 7 "The text." grantee
            , IssueEdited 7 "The text." grantee "grantee" False
            ]
      map (decide baseWho{whoMilestone = False}) events `shouldBe` replicate 4 (refuse CodeNotMilestone "Not a milestone issue." Nothing)

    it "refuses the start label of another name" $
      decide baseWho (IssueLabeled 7 "reviewer" "other-label")
        `shouldBe` refuse CodeIgnored "Only the start label starts a review." Nothing

    it "takes the start label like a /verify: charged for a grantee, uncharged and forced for a reviewer" $ do
      decide baseWho (IssueLabeled 7 "grantee" "review")
        `shouldBe` start ByLabel (Just "grantee") True False Nothing
      decide baseWho (IssueLabeled 7 "reviewer" "review")
        `shouldBe` start ByLabel (Just "reviewer") False True Nothing

    it "starts a manual run charged for a grantee, uncharged and forced for anyone else" $ do
      decide baseWho (ManualDispatch 7 (Just "grantee") Review Nothing)
        `shouldBe` start ByManual (Just "grantee") True False Nothing
      decide baseWho (ManualDispatch 7 (Just "other") Review Nothing)
        `shouldBe` start ByManual (Just "other") False True Nothing

    it "forces a measurement, whoever dispatches it" $
      decide baseWho (ManualDispatch 7 (Just "grantee") Measure Nothing)
        `shouldBe` measure (start ByManual (Just "grantee") True True Nothing)

    it "refuses a manual dispatch on a closed issue for a grantee" $
      decide baseWho{whoOpen = False} (ManualDispatch 7 (Just "grantee") Review Nothing)
        `shouldBe` refuse CodeClosed "The issue is closed. The grantee can start a review only on an open issue." Nothing

    it "refuses a manual dispatch by an outsider on a non-milestone issue" $
      decide baseWho{whoMilestone = False, whoExcluded = True} (ManualDispatch 7 (Just "other") Review Nothing)
        `shouldBe` refuse CodeNotMilestone "Not a milestone issue." Nothing

  describe "dailyDecision" $ do
    it "skips a closed issue" $
      dailyDecision baseWho{whoOpen = False} "hash" `shouldBe` refuse CodeClosed "The daily pass skips closed issues." Nothing

    it "skips an issue with no report of the grantee set" $
      dailyDecision baseWho{whoReported = False} "hash"
        `shouldBe` refuse CodeNoReport "Daily pass: no delivery report on this issue." Nothing

    it "starts when no review was posted yet" $
      dailyDecision baseWho "hash-of-now" `shouldBe` daily

    it "starts when the report changed since the posted review" $ do
      let who = baseWho{whoState = (emptyState 7){stateReportHash = Just "hash-of-posted"}}
      dailyDecision who "hash-of-now" `shouldBe` daily

    it "skips an issue whose report is as the posted review read it" $ do
      let who = baseWho{whoState = (emptyState 7){stateReportHash = Just "hash-of-now"}}
      dailyDecision who "hash-of-now"
        `shouldBe` refuse CodeUnchanged "Daily pass: nothing changed since the review the comment shows." Nothing
  where
    unlinked =
      "A delivery report by `other` was found. This account is not linked to the grant. \
      \A listed reviewer can link it and start the review with `/verify @other`."
    refuse code reason reaction = No (Refusal code reason reaction)
    withoutComment base = case base of
      Start request -> Start request{requestCommentId = Nothing}
      _ -> base
    measure base = case base of
      Start request -> Start request{requestMode = Measure}
      _ -> base
    said reason links base = case base of
      Start request -> Start request{requestReason = reason, requestLink = links}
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
    quota = "Run limit reached: 3 runs a day per milestone (UTC). The daily pass picks up later changes, and a listed reviewer can run `/verify`."
