-- | What a consumer notices of 'Dfreview.Checks.Report': which texts read
-- as a delivery report, which comments are the report, what a grantee
-- said before and after it, and what other accounts said before it.
module Dfreview.Checks.ReportSpec (spec) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Dfreview.Checks.Report (bareComments, bodyIsReport, commentLooksLikeReport, cutOthers, earlierComments, laterComments, looksLikeReport, orShortComments, othersBefore, ownWords, pickReport, postedReport, unlinkedAuthors, unlinkedCommenters)
import Dfreview.GitHub (Comment (..), Issue (..))
import Dfreview.Types.Milestone (ReportComment (..))
import Test.Hspec (Spec, describe, it, shouldBe)

at :: Text -> UTCTime
at = fromMaybe (error "bad time") . iso8601ParseM . T.unpack

comment :: Int -> Text -> Text -> Text -> Comment
comment ident author created body =
  Comment
    { commentId = ident
    , commentAuthor = author
    , commentBody = body
    , commentCreatedAt = at created
    , commentUpdatedAt = at created
    , commentUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1#issuecomment-" <> T.pack (show ident)
    , commentNodeId = ""
    }

issue :: Text -> Text -> Issue
issue author body =
  Issue
    { issueNumber = 1
    , issueTitle = "Milestone 2"
    , issueBody = body
    , issueOpen = True
    , issueAuthor = author
    , issueLabels = []
    , issueAssignees = []
    , issueIsPull = False
    , issueCreatedAt = at "2026-01-01T00:00:00Z"
    , issueUpdatedAt = at "2026-01-01T00:00:00Z"
    , issueClosedAt = Nothing
    , issueUrl = "https://github.com/canton-foundation/canton-dev-fund/issues/1"
    }

-- A text that reads as a report: it says what was delivered and links it.
sampleReport :: Text
sampleReport =
  T.unlines
    [ "We delivered milestone 2 of the grant. The scanner now covers every node"
    , "of a LocalNet, and the ledger keeps its state across a restart. The code"
    , "is released at https://github.com/acme/sdk/tree/v1.2.0, and the packages"
    , "were published as @acme/ledger@1.2.0 and @acme/scanner@1.2.0 the same day."
    , "The evidence of each acceptance criterion is linked: the run of the suite"
    , "of tests is at https://acme.example/report, and the third-party letters"
    , "of support are linked from https://acme.example/letters."
    ]

-- A comment that reads as a report with one link, which an issue body
-- would need two of.
oneLinkReport :: Text
oneLinkReport =
  T.unlines
    [ "We delivered milestone 2 of the grant. The scanner now covers every node"
    , "of a LocalNet, and the ledger keeps its state across a restart. Each of"
    , "the acceptance criteria is met: the tests of the suite pass on the main"
    , "branch, the guide explains how to run the scanner on a node of your own,"
    , "and the code is at https://github.com/acme/sdk/tree/v1.2.0 for review."
    ]

spec :: Spec
spec = do
  describe "looksLikeReport" $ do
    it "takes a text that says what was delivered and links it" $
      looksLikeReport sampleReport `shouldBe` True
    it "refuses a text with one link" $
      looksLikeReport "We delivered the work. See https://acme.example/report." `shouldBe` False
    it "counts a link whose scheme is in capitals" $
      looksLikeReport "We delivered the work. See https://acme.example/report and [the letters](HTTPS://acme.example/letters)." `shouldBe` True
    it "refuses a text that quotes someone else" $
      looksLikeReport ("Originally posted by @someone\n" <> sampleReport) `shouldBe` False
    it "refuses a delivery word with no links" $
      looksLikeReport "We delivered the work. The evidence went to the committee." `shouldBe` False

  describe "commentLooksLikeReport" $ do
    -- oneLinkReport without a word that says it is about the delivery
    let plain = T.replace "We delivered milestone 2 of the grant." "We worked on the grant." (T.replace "the acceptance criteria" "the points we set" oneLinkReport)
    it "takes a comment long enough to be a report, with a delivery word and one link, also beside one that leads to no web page" $
      map commentLooksLikeReport [oneLinkReport, oneLinkReport <> "See [docs/guide.md](docs/guide.md)."] `shouldBe` [True, True]
    it "takes a report that is written in HTML, with its one link there" $
      commentLooksLikeReport ("<p>" <> T.replace "https://github.com/acme/sdk/tree/v1.2.0" "<a href=\"https://github.com/acme/sdk/tree/v1.2.0\">v1.2.0</a>" oneLinkReport <> "</p>") `shouldBe` True
    it "takes a report that shows a picture and links nothing" $
      commentLooksLikeReport (T.replace "https://github.com/acme/sdk/tree/v1.2.0" "<img width=\"900\" alt=\"result\" src=\"https://github.com/user-attachments/assets/abc\" />" oneLinkReport) `shouldBe` True
    it "refuses a short comment with many pictures, in HTML and in Markdown, which add no words to it" $ do
      let screens picture = "The screens of the release:\n" <> T.replicate 4 (picture <> "\n")
      map (commentLooksLikeReport . screens) ["<img width=\"1512\" height=\"982\" alt=\"Image\" src=\"https://github.com/user-attachments/assets/0f1e2d3c-4b5a-4c6d-8e7f-0a1b2c3d4e5f\" />", "![Image](https://github.com/user-attachments/assets/0f1e2d3c-4b5a-4c6d-8e7f-0a1b2c3d4e5f)"]
        `shouldBe` [False, False]
    it "counts the words of a comment in HTML without the tags, and none that it quotes there" $ do
      let points = "<ul>" <> T.replicate 12 "<li><strong>Delivered</strong></li>" <> "<li><a href=\"https://github.com/acme/sdk\">SDK</a></li></ul>"
      map commentLooksLikeReport [points, "<blockquote>" <> oneLinkReport <> "</blockquote><p>Thanks for the work!</p>"] `shouldBe` [False, False]
    it "refuses a short comment, even with two links" $
      commentLooksLikeReport "Delivered: https://github.com/acme/sdk and https://acme.example/report." `shouldBe` False
    it "takes a comment from 301 characters on" $ do
      let ofLength n = T.take n ("Delivered: https://github.com/acme/sdk " <> T.replicate 300 "x")
      map (commentLooksLikeReport . ofLength) [300, 301] `shouldBe` [False, True]
    it "refuses a comment that quotes someone else, and one whose only link leads to no web page" $ do
      commentLooksLikeReport ("Originally posted by @someone\n" <> oneLinkReport) `shouldBe` False
      commentLooksLikeReport (T.replace "https://github.com/acme/sdk/tree/v1.2.0" "[docs/guide.md](docs/guide.md)" oneLinkReport) `shouldBe` False
    it "takes the words a comment uses for its delivery, such as milestone 2 and submission" $ do
      commentLooksLikeReport plain `shouldBe` False
      commentLooksLikeReport (plain <> "This closes milestone 2.") `shouldBe` True
      commentLooksLikeReport (plain <> "I changed the submission now.") `shouldBe` True
      let others = ["delivery", "deliverables", "submitting", "evidences", "complete", "release", "published", "acceptance criteria", "documentation of", "available at", "available here"]
      filter (not . commentLooksLikeReport . (plain <>)) others `shouldBe` []
    it "takes every delivery word that an issue body needs, such as merged" $ do
      commentLooksLikeReport (plain <> "The scanner is live.") `shouldBe` True
      commentLooksLikeReport (plain <> "The fix is merged.") `shouldBe` True
      commentLooksLikeReport (plain <> "We shipped the scanner.") `shouldBe` True

  describe "bodyIsReport" $
    it "takes a grantee's body that reads as a report, and no one else's" $
      map (bodyIsReport (== "acme")) [issue "Acme" sampleReport, issue "acme" "The milestone's list is here.", issue "stranger" sampleReport]
        `shouldBe` [True, False, False]

  describe "pickReport" $ do
    let isGrantee login = login `elem` ["acme", "alice"]
        grantees' = isGrantee

    it "takes the issue body when the author is a grantee and it reads as a report" $ do
      let found = pickReport grantees' Nothing (issue "acme" sampleReport) []
      map reportId found `shouldBe` [0]

    it "does not take the body of an account outside the grantee set" $ do
      let found = pickReport grantees' Nothing (issue "stranger" sampleReport) []
      found `shouldBe` []

    it "does not take a bot's body" $ do
      let found = pickReport grantees' Nothing (issue "milestone-tracker[bot]" sampleReport) []
      found `shouldBe` []

    it "takes the grantee's report-like comments when the body is none" $ do
      let first' = comment 11 "acme" "2026-01-05T10:00:00Z" sampleReport
          other = comment 12 "bob" "2026-01-06T10:00:00Z" sampleReport
          found = pickReport grantees' Nothing (issue "someone" "The milestone's list is here.") [other, first']
      map reportId found `shouldBe` [11]

    it "gives an issue's body and a comment that are written in HTML in Markdown" $ do
      let inHtml = "<h2>Delivery</h2>\n<p>" <> sampleReport <> "</p>"
          bodies body comments = map (T.strip . reportBody) (pickReport grantees' Nothing (issue "acme" body) comments)
      [bodies inHtml [], bodies "Nothing to see." [comment 11 "acme" "2026-01-05T10:00:00Z" inHtml]]
        `shouldBe` replicate 2 ["## Delivery\n\n" <> T.unwords (T.lines sampleReport)]

    it "keeps every report-like comment of the first author, oldest first" $ do
      let one = comment 11 "acme" "2026-01-05T10:00:00Z" sampleReport
          two = comment 12 "acme" "2026-01-06T10:00:00Z" sampleReport
          other = comment 13 "bob" "2026-01-07T10:00:00Z" sampleReport
          found = pickReport grantees' Nothing (issue "someone" "Nothing to see.") [two, other, one]
      map reportId found `shouldBe` [11, 12]

    it "leaves out a comment that is mostly a quote of someone else" $ do
      let quoted =
            T.unlines
              [ "> We will deliver next week, with the code at"
              , "> https://github.com/acme/sdk and https://acme.example/evidence."
              , "We delivered. See above for the links and the evidence."
              ]
          c = comment 11 "acme" "2026-01-05T10:00:00Z" quoted
          found = pickReport grantees' Nothing (issue "someone" "Nothing here.") [c]
      found `shouldBe` []

  describe "orShortComments" $
    it "keeps a report, and without one takes the grantee's comments with a link or a picture of their own, oldest first" $ do
      let short ident author = comment ident author ("2026-01-0" <> T.pack (show (20 - ident)) <> "T10:00:00Z")
          pulls = "PRs: https://github.com/acme/sdk/pull/7"
          comments =
            [ short 11 "acme" pulls
            , short 12 "Alice" ("The rest is in " <> pulls)
            , short 13 "acme" "The report follows tomorrow."
            , short 14 "acme" ("> " <> pulls)
            , short 15 "acme" ("_Originally posted by @bob in " <> pulls <> "_")
            , short 16 "bob" pulls
            , short 17 "tracker[bot]" pulls
            , short 18 "acme" "The count:\n\n![result](https://github.com/user-attachments/assets/abc)"
            ]
          taken = map reportId . orShortComments (`elem` ["acme", "alice", "tracker[bot]"]) comments
          report = pickReport (== "acme") Nothing (issue "acme" sampleReport) []
      taken report `shouldBe` [0]
      taken [] `shouldBe` [18, 12, 11]

  describe "postedReport" $ do
    let isGrantee login = login `elem` ["acme", "alice"]
        bob = comment 11 "bob" "2026-01-05T10:00:00Z" sampleReport

    it "takes an account outside the grantee set whose report, a comment or the issue body, the review would read once the account is in it" $ do
      postedReport isGrantee (issue "someone" "Nothing here.") [bob] "bob" `shouldBe` True
      postedReport isGrantee (issue "Bob" sampleReport) [] "BOB" `shouldBe` True

    it "refuses one whose report the review would not read, since a grantee's issue body is the report" $
      postedReport isGrantee (issue "acme" sampleReport) [bob] "bob" `shouldBe` False

    it "takes an account that posted only a short comment with a link, also beside a report by another account outside the grant, unless the grantee set has a report" $ do
      let short = comment 11 "bob" "2026-01-05T10:00:00Z" "PRs: https://github.com/acme/sdk/pull/7"
      postedReport isGrantee (issue "someone" "Nothing here.") [short] "bob" `shouldBe` True
      postedReport isGrantee (issue "someone" sampleReport) [short] "bob" `shouldBe` True
      postedReport isGrantee (issue "acme" sampleReport) [short] "bob" `shouldBe` False

    it "refuses a bot, which is never in the grantee set" $
      postedReport isGrantee (issue "tracker[bot]" sampleReport) [] "tracker[bot]" `shouldBe` False

  describe "unlinkedAuthors" $ do
    let isGrantee login = login `elem` ["acme", "alice"]
        unlinked issue' comments = unlinkedAuthors ["reviewer", "champion"] (pickReport isGrantee Nothing issue' comments) issue' comments

    it "takes each account outside the grant that posted a report, once and oldest report first, and no bot, and no listed reviewer or champion in any letter case" $ do
      let bob = comment 11 "bob" "2026-01-05T10:00:00Z" sampleReport
          carol = comment 12 "Carol" "2026-01-06T10:00:00Z" sampleReport
          bobAgain = comment 13 "bob" "2026-01-07T10:00:00Z" sampleReport
          reviewer = comment 14 "Reviewer" "2026-01-04T10:00:00Z" sampleReport
          bot = comment 15 "github-actions" "2026-01-03T10:00:00Z" sampleReport
          champion = comment 16 "champion" "2026-01-02T10:00:00Z" sampleReport
      unlinked (issue "someone" "Nothing here.") [carol, bobAgain, reviewer, bot, champion, bob] `shouldBe` ["bob", "carol"]
      unlinked (issue "bob" sampleReport) [] `shouldBe` ["bob"]

    it "takes only the issue's author when the body reads as a report, as the review would then read no comment" $ do
      let bob = comment 11 "bob" "2026-01-05T10:00:00Z" sampleReport
      unlinked (issue "carol" sampleReport) [bob] `shouldBe` ["carol"]

    it "takes none when the grantee set has a report" $ do
      let acme = comment 11 "acme" "2026-01-05T10:00:00Z" sampleReport
          bob = comment 12 "bob" "2026-01-06T10:00:00Z" sampleReport
      unlinked (issue "someone" "Nothing here.") [acme, bob] `shouldBe` []

    it "takes no bot whose issue body reads as a report, and nobody when no account posted one" $ do
      unlinked (issue "milestone-tracker[bot]" sampleReport) [] `shouldBe` []
      unlinked (issue "someone" "Nothing here.") [] `shouldBe` []

  describe "unlinkedCommenters" $ do
    let pulls = "PRs: https://github.com/acme/sdk/pull/7"
        by ident author = comment ident author ("2026-01-0" <> T.pack (show ident) <> "T10:00:00Z")
        commenters = unlinkedCommenters (== "acme")

    it "takes each account not linked to the grant that posted a comment with a link of its own, once and newest comment first, and no bot, and no grantee in any letter case" $ do
      let comments =
            [ by 1 "acme" pulls
            , by 2 "Acme" pulls
            , by 3 "github-actions" pulls
            , by 4 "erin" ("> " <> pulls)
            , by 5 "bob" pulls
            , by 6 "frank" "When is it due?"
            , by 7 "Carol" pulls
            , by 8 "dave" pulls
            , by 9 "bob" pulls
            ]
      commenters [] comments `shouldBe` ["bob", "dave", "carol"]

    it "takes none when the review reads a delivery, and nobody when no such account posted a comment with a link" $ do
      let own = by 1 "acme" pulls
      commenters (orShortComments (== "acme") [own] []) [own, by 2 "bob" pulls] `shouldBe` []
      commenters [] [own] `shouldBe` []

  describe "bareComments" $ do
    let by ident author = comment ident author ("2026-01-0" <> T.pack (show ident) <> "T10:00:00Z")
        done ident = by ident "Acme" "The scanner is on main."
        pulls = by 3 "acme" "PRs: https://github.com/acme/sdk/pull/7"
        bare = bareComments (`elem` ["acme", "acme-ci[bot]"])

    it "gives the grantee's comments with neither a link nor a picture, not even in a quote, oldest first, and no command, no bot's and no other account's" $ do
      let picture = by 4 "acme" "![result](https://github.com/user-attachments/assets/abc)"
          quoting = by 5 "acme" "> See https://acme.example/run\n\nDone."
          command = by 6 "acme" "/verify"
          inHtml = by 10 "acme" "<p><a href=\"https://acme.example/run\">The run</a></p>"
      bare [] [done 9, pulls, picture, quoting, command, inHtml, by 7 "acme-ci[bot]" "Built.", by 8 "bob" "When is it due?", done 2] `shouldBe` map commentUrl [done 2, done 9]
      bare [] [pulls] `shouldBe` []

    it "gives none when the review reads a delivery" $
      bare (orShortComments (== "acme") [pulls] []) [pulls, done 9] `shouldBe` []

  describe "reportEditedAt" $ do
    it "takes the body's last edit as given, not the issue's last change, which any comment moves" $ do
      let commented = (issue "acme" sampleReport){issueUpdatedAt = at "2026-01-09T00:00:00Z"}
      reportEditedAt <$> pickReport (const True) (Just (at "2026-01-03T00:00:00Z")) commented [] `shouldBe` [Just (at "2026-01-03T00:00:00Z")]
      reportEditedAt <$> pickReport (const True) Nothing commented [] `shouldBe` [Nothing]

    it "is set when the comment was edited more than a second after it was created" $ do
      let c = (comment 11 "acme" "2026-01-05T10:00:00Z" sampleReport){commentUpdatedAt = at "2026-01-05T11:00:00Z"}
          found = pickReport (const True) Nothing (issue "someone" "Nothing here.") [c]
      reportEditedAt <$> found `shouldBe` [Just (at "2026-01-05T11:00:00Z")]

    it "is not set for a timestamp within a second of the creation" $ do
      let c = (comment 11 "acme" "2026-01-05T10:00:00Z" sampleReport){commentUpdatedAt = at "2026-01-05T10:00:00.500Z"}
          found = pickReport (const True) Nothing (issue "someone" "Nothing here.") [c]
      reportEditedAt <$> found `shouldBe` [Nothing]
      reportEditedAt <$> pickReport (const True) (Just (at "2026-01-01T00:00:00.500Z")) (issue "acme" sampleReport) [] `shouldBe` [Nothing]

  describe "laterComments" $ do
    it "holds the report author's comments after the last comment of the report" $ do
      let report = ReportComment 11 "acme" (at "2026-01-05T10:00:00Z") Nothing "" sampleReport
          after = comment 12 "acme" "2026-01-06T10:00:00Z" "We also released the docs."
          before = comment 10 "acme" "2026-01-04T10:00:00Z" "Working on it."
          stranger = comment 13 "bob" "2026-01-06T11:00:00Z" "Looks good."
          found = laterComments [report] [before, after, stranger]
      map reportId found `shouldBe` [12]

    it "holds none when the report is empty" $
      laterComments [] [] `shouldBe` []

  describe "earlierComments" $ do
    let said ident author = comment ident author "2026-01-04T10:00:00Z" "The adoption report is at https://acme.example/adoption."
        part ident = ReportComment ident "acme" (at "2026-01-05T10:00:00Z") Nothing (commentUrl (said ident "acme")) sampleReport
        idsOf reviewers reports = map reportId . earlierComments (`elem` ["acme", "acme-dev"]) reviewers reports

    it "holds the comments that the grantee set posted before the report, however short, and none after it" $ do
      earlierComments (== "acme") [] [part 11] [said 9 "Acme"]
        `shouldBe` [ReportComment 9 "acme" (at "2026-01-04T10:00:00Z") Nothing (commentUrl (said 9 "Acme")) "The adoption report is at https://acme.example/adoption."]
      idsOf [] [part 11] [said 9 "acme", said 10 "acme-dev", said 12 "acme"] `shouldBe` [9, 10]

    it "holds one between two parts of the report, and neither part" $ do
      let posted ident = (said ident "acme"){commentBody = sampleReport, commentCreatedAt = at "2026-01-05T10:00:00Z", commentUpdatedAt = at "2026-01-05T10:00:00Z"}
      idsOf [] [part 11, part 13] [posted 11, said 12 "acme", posted 13] `shouldBe` [12]

    it "leaves out a bot's comment and one of an account outside the grant" $
      map reportId (earlierComments (/= "bob") [] [part 11] [said 8 "acme-ci[bot]", said 9 "bob", said 10 "acme"]) `shouldBe` [10]

    it "leaves out a reviewer's or a champion's comment, also when the grantee set holds the account, unless the report is theirs" $ do
      let comments = [said 9 "acme", said 10 "acme-dev"]
      idsOf ["acme-dev"] [part 11] comments `shouldBe` [9]
      idsOf ["acme", "acme-dev"] [part 11] comments `shouldBe` [9]

    it "holds none when the report is the issue's body or there is none" $
      map (\reports -> idsOf [] reports [said 9 "acme"]) [[part 0], []] `shouldBe` [[], []]

  describe "othersBefore" $ do
    let report = ReportComment 11 "acme" (at "2026-01-05T10:00:00Z") Nothing "" sampleReport

    it "holds the comments that other accounts posted before the report, each whole" $ do
      let first = comment 9 "Bob" "2026-01-03T10:00:00Z" "We run the SDK in our wallet."
          second = comment 10 "eve" "2026-01-04T10:00:00Z" "So do we."
      othersBefore (== "acme") [] [report] [first, second]
        `shouldBe` [ ReportComment 9 "bob" (at "2026-01-03T10:00:00Z") Nothing (commentUrl first) "We run the SDK in our wallet."
                   , ReportComment 10 "eve" (at "2026-01-04T10:00:00Z") Nothing (commentUrl second) "So do we."
                   ]

    it "keeps at most 120,000 characters of them together, an equal share of each" $ do
      let long ident = comment ident "eve" "2026-01-04T10:00:00Z" (T.replicate 60_001 "a")
      map reportBody (othersBefore (== "acme") [] [report] [long 9, long 10]) `shouldBe` replicate 2 (T.replicate 59_999 "a" <> "…")

    it "keeps no text that one of them hides in an HTML comment, also in one that is too long to keep whole" $
      map reportBody (othersBefore (== "acme") [] [report] [comment 9 "bob" "2026-01-03T10:00:00Z" ("We run it.<!--" <> T.replicate 120_000 "a" <> "-->")]) `shouldBe` ["We run it."]

    it "gives one that is written in HTML in Markdown, without what it hides" $
      map (T.strip . reportBody) (othersBefore (== "acme") [] [report] [comment 9 "bob" "2026-01-03T10:00:00Z" "<p>We run <b>it</b>.<!-- so far --></p>"]) `shouldBe` ["We run **it**."]

    it "leaves out a bot's comment, a grantee's and one after the first part of the report" $ do
      let bot = comment 8 "acme-ci[bot]" "2026-01-03T10:00:00Z" "The build passed."
          own = comment 9 "Acme" "2026-01-04T10:00:00Z" "Working on it."
          after = comment 12 "bob" "2026-01-06T10:00:00Z" "We run the SDK in our wallet."
          secondPart = report{reportId = 13, reportCreatedAt = at "2026-01-07T10:00:00Z"}
      othersBefore (== "acme") [] [report, secondPart] [bot, own, after] `shouldBe` []

    it "holds a reviewer's comment only when the report links it, as people of a team that adopts the work can also be reviewers" $ do
      let confirmed = comment 9 "Bob" "2026-01-03T10:00:00Z" "We run the SDK in our wallet."
          vote = comment 10 "bob" "2026-01-04T10:00:00Z" "/vote"
          linking = report{reportBody = "Adopted by Bob: [comment](" <> commentUrl confirmed <> ")."}
      map (\made -> map reportId (othersBefore (== "acme") ["bob"] [made] [confirmed, vote])) [report, linking] `shouldBe` [[], [9]]

    it "holds none when there is no report" $
      othersBefore (== "acme") [] [] [comment 10 "bob" "2026-01-04T10:00:00Z" "We run the SDK in our wallet."] `shouldBe` []

  describe "cutOthers" $
    it "leaves comments with at most 120,000 characters together as they are, and else cuts each at an equal share" $ do
      let long size = T.replicate size "a"
          cutTexts = map reportBody . cutOthers . map (ReportComment 9 "eve" (at "2026-01-04T10:00:00Z") Nothing "")
      map cutTexts [[], [long 119_999, long 1], [long 60_000, long 60_001], [long 120_001]]
        `shouldBe` [[], [long 119_999, long 1], [long 60_000, long 59_999 <> "…"], [long 119_999 <> "…"]]

  describe "ownWords" $
    it "joins what the comments say, with an empty line for each line they quote from someone else" $ do
      let said ident = ReportComment ident "acme" (at "2026-01-05T10:00:00Z") Nothing ""
      ownWords [said 11 "> Where is the code?\nIn acme/sdk.", said 12 "Released today."]
        `shouldBe` "\nIn acme/sdk.\n\nReleased today."
