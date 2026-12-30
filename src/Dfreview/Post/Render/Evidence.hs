-- | The @### Evidence check@ section: whether the delivery report holds
-- what a reviewer needs, what is missing and what the grantee is asked to
-- add, what the report need not add, why the review stopped or went on, and
-- how to start it again by editing the report, within the daily run limit.
-- A review that read no report names the accounts not linked to the grant
-- that posted one or, if none did, a comment with a link or a picture, says
-- how each gets linked, and counts the grantee's comments with neither.
module Dfreview.Post.Render.Evidence
  ( evidenceSection
  , evidenceState
  , criteriaLines
  , alsoAskedTitle
  , undecidedTitle
  , droppedTitle
  , itemWhy
  , askWords
  , droppedWords
  ) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (partition, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Champion (isChampion)
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (plain, prose)
import Dfreview.Post.Input (ReviewData (..), assessmentOf, reviewSpec)
import Dfreview.Post.Recheck (Rechecked (..), sourceChanged)
import Dfreview.Post.Render.Fold (counted, folded)
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Post.Render.Sources (numberedSources, sourceWords, sourcesEnd)
import Dfreview.Text (code, more, plural, sentenceList, upTo)
import Dfreview.Trigger.Status (granteesList, unlinkedLine, whoCanVerify)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..), droppedAsks)
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), DroppedAsk (..), ItemState (..), alsoAskedItems, itemReason, missingItems, noReportFound, undecidedItems)
import Dfreview.Types.Milestone (Criterion (..), Spec (..))
import Dfreview.Types.Run (Mode (..), RunInfo (..), Trigger (..))
import Dfreview.Types.Writes (StartArtifact (..))

-- | The section, as lines. A review with no evidence check has no section.
evidenceSection :: Int -> ReviewData -> Rechecked -> [Text]
evidenceSection issue review rechecked = case reviewEvidence review of
  Nothing -> []
  Just evidence -> heading <> [""] <> body
    where
      completeness = evidenceCompleteness evidence
      criteria = specCriteria (reviewSpec review)
      unmapped = leftToReview review evidence
      heading = ["### Evidence check: " <> evidenceState review evidence]
      body
        | completenessNoReport completeness = noReportLines review <> [""]
        | otherwise =
            maybe [] (\why -> [why, ""]) unmapped
              <> missingLines issue criteria completeness
              <> [""]
              <> stopLines review evidence
              <> [""]
              <> cantVerifyLines issue completeness
              <> alsoAsked issue completeness
              <> undecidedLines issue completeness
              <> droppedLines issue rechecked evidence

-- | What the evidence check found, as its heading and the comment's summary
-- say it.
evidenceState :: ReviewData -> EvidenceArtifact -> Text
evidenceState review evidence = stateWord completeness (checksUnlinked (reviewChecks review)) undecided
  where
    completeness = evidenceCompleteness evidence
    undecided = isJust (leftToReview review evidence) || not (null (undecidedItems completeness))

-- | The heading's word: what the evidence check found. A review that read
-- no report says whether only accounts not linked to the grant posted one.
-- With nothing missing, criteria or items left undecided make it partly
-- checked.
stateWord :: Completeness -> [Text] -> Bool -> Text
stateWord completeness unlinked undecided
  | noReport && not (null unlinked) = "report not linked to the grant"
  | noReport = "no delivery report"
  | null missing && undecided = "partly checked"
  | null missing = "complete"
  | otherwise = "incomplete"
  where
    noReport = completenessNoReport completeness
    missing = missingItems completeness

-- | Why the evidence of some criteria is left to the review: the evidence
-- map was not made in this run, or did not finish. Without an AI review it
-- is left to a reviewer, unless the evidence check stopped the review.
leftToReview :: ReviewData -> EvidenceArtifact -> Maybe Text
leftToReview review evidence
  | all decided (completenessCriteria (evidenceCompleteness evidence)) = Nothing
  | isNothing (assessmentOf review) =
      Just ("The bot did not check which criteria have evidence" <> if evidenceStop evidence then "." else ", so a reviewer has to.")
  | isNothing (evidenceMap evidence) = Just "The evidence map was not made in this run; the evidence for each criterion is left to the review."
  | otherwise = Just "The evidence map did not finish; criteria without a decision are left to the review."
  where
    decided criterion = criterionEvidenceState criterion /= Undecided

-- | The lines of a review that found no report of the grantee set: for each
-- account not linked to the grant that posted one, the words of its status
-- line, with who can link it and how; else that the issue holds no report,
-- how many comments of the grantee's have no link and no picture, whose
-- comments with one the review did not read, and how such a comment is read
-- in its place, also one by a listed reviewer or a champion.
noReportLines :: ReviewData -> [Text]
noReportLines review = case checksUnlinked checks of
  [] ->
    [ noReportFound
        <> bareWords (checksBareComments checks)
        <> commentersWords linker commenters
        <> reviewersWords linker reviewers
    ]
  unlinked -> map (`unlinkedLine` Just linker) unlinked
  where
    checks = reviewChecks review
    start = reviewStart review
    champions = startChampions start
    linker = whoCanVerify champions
    (reviewers, commenters) = partition reviews (checksUnlinkedCommenters checks)
    reviews login = isChampion champions login || login `elem` startReviewers start

-- | How many comments the grantee posted without a link or a picture, with a
-- link to the last of them, as a sentence after another; nothing when there
-- are none.
bareWords :: [Text] -> Text
bareWords comments = case unsnoc comments of
  Nothing -> ""
  Just (_, newest) ->
    " The grantee posted "
      <> sourceWords [(plural (length comments) "comment", Just newest)]
      <> " without a link or a picture, which the review did not read as a report."

-- | That the review did not read what these accounts not linked to the grant
-- posted with a link or a picture, and who can link one that delivered, as
-- sentences after another; nothing when there are none. At most five are
-- named, the last that commented.
commentersWords :: Text -> [Text] -> Text
commentersWords linker accounts = case accounts of
  [] -> ""
  [_] -> notRead "this account is"
  _ -> notRead "these accounts are"
  where
    notRead who =
      " The review did not read what "
        <> postedWords accounts
        <> ", because "
        <> who
        <> " not linked to the grant. When a comment with a link or a picture is the delivery, a "
        <> linker
        <> " can link its author to the grant and start the review with `/verify @login`."

-- | What these accounts posted with a link or a picture, with at most five
-- of them named.
postedWords :: [Text] -> Text
postedWords accounts = upTo 5 more (map code accounts) <> " posted with a link or a picture"

-- | That @/verify \@login@ links none of these listed reviewers and
-- champions, who posted a comment with a link or a picture too, and how the
-- account of one who delivered is linked and who then starts the review, as
-- sentences after another; nothing when there are none. At most five are
-- named, the last that commented.
reviewersWords :: Text -> [Text] -> Text
reviewersWords linker accounts
  | null accounts = ""
  | otherwise =
      " The command `/verify @login` links no listed reviewer and no champion to the grant. When the delivery is what "
        <> postedWords accounts
        <> ", Foundation staff name the account for this grant in "
        <> granteesList
        <> " first, under the grant's merged proposal, which this issue has to name. After that, a "
        <> linker
        <> " can start the review with `/verify`."

-- | One line per missing item, with what the grantee is asked to add, and
-- under EC-G2 the criteria that have no evidence.
missingLines :: Int -> [Criterion] -> Completeness -> [Text]
missingLines issue criteria completeness = concatMap linesOf (missingItems completeness)
  where
    linesOf item
      | checkedId item == "EC-G2" = missingLine issue item : criteriaLines under criteria completeness
      | otherwise = [missingLine issue item]
    under ident text = "  - `" <> lineId issue "evidence" ident <> "` " <> text

-- | Under EC-G2, one line per criterion with no evidence, made of the
-- line's id and its text: the criterion's id, its words and why it has no
-- evidence. Criteria with the same words, as a deliverable that the
-- acceptance list repeats, share the line of the first, which names each of
-- them. The grader's sheet shows the same lines
-- ("Dfreview.Eval.Sheet.Reveal").
criteriaLines :: (Text -> Text -> a) -> [Criterion] -> Completeness -> [a]
criteriaLines line criteria completeness =
  [ line ("EC-G2|" <> criterionId criterion) (named criterion <> ", \"" <> plain 120 (criterionText criterion) <> "\": " <> sentence (plain 200 (fromMaybe "" why)))
  | (criterion, why) <- nubOrdOn (criterionText . fst) lacking
  ]
  where
    lacking =
      [ (criterion, criterionEvidenceWhy evidence)
      | criterion <- criteria
      , evidence <- completenessCriteria completeness
      , criterionEvidenceItem evidence == criterionId criterion
      , criterionEvidenceState evidence == NoEvidence
      ]
    named criterion = sentenceList [criterionId same | (same, _) <- lacking, criterionText same == criterionText criterion]

-- | A missing or undecided item's line: its id, its title, why it is so,
-- and the ask.
missingLine :: Int -> CheckedItem -> Text
missingLine issue item = T.stripEnd (itemLine issue item) <> " " <> askWords item

-- | How an item's line starts: its id, and its title in bold.
itemStart :: Int -> CheckedItem -> Text
itemStart issue item = "- `" <> lineId issue "evidence" (checkedId item) <> "` **" <> sentence (plain 160 (checkedTitle item)) <> "** "

-- | The items asked only for criteria whose evidence went to the committee
-- or is offered on request, which are Can't verify and do not stop the
-- review.
cantVerifyLines :: Int -> Completeness -> [Text]
cantVerifyLines issue completeness
  | null held = []
  | otherwise =
      ["These are asked for only for criteria whose evidence went to the committee or is offered on request, so they are Can't verify and do not stop the review:", ""]
        <> map (itemLine issue) held
        <> [""]
  where
    held = [item | item <- completenessItems completeness, checkedState item == CantVerify]

-- | The missing items that do not stop the review, in a fold: each with
-- its title, why it is missing, and the ask.
alsoAsked :: Int -> Completeness -> [Text]
alsoAsked issue = notStopping alsoAskedTitle . map (missingLine issue) . alsoAskedItems

-- | The title of the fold of missing items that do not stop the review,
-- before its count. The grader's sheet shows it before such an item's
-- line ("Dfreview.Eval.Sheet.Reveal").
alsoAskedTitle :: Text
alsoAskedTitle = "Reviewers have also asked for these on this kind of milestone"

-- | The items that code could not decide, in a fold: each with its title,
-- what is unclear, and the ask.
undecidedLines :: Int -> Completeness -> [Text]
undecidedLines issue = notStopping undecidedTitle . map (missingLine issue) . undecidedItems

-- | The title of the fold of items that code could not decide, before its
-- count, which the grader's sheet shows as it shows 'alsoAskedTitle'.
undecidedTitle :: Text
undecidedTitle = "The evidence check did not decide these"

-- | The items that the evidence check dropped from its asks, in a fold: each
-- with its title, why the report need not add it and what shows that.
droppedLines :: Int -> Rechecked -> EvidenceArtifact -> [Text]
droppedLines issue rechecked evidence =
  notStopping droppedTitle [itemStart issue item <> droppedWords rechecked ask | (item, ask) <- droppedAsks evidence]

-- | The title of the fold of dropped items, before its count, which the
-- grader's sheet shows as it shows 'alsoAskedTitle'.
droppedTitle :: Text
droppedTitle = "The evidence check found that the report need not add these"

-- | A fold of items that do not stop the review, with their count in its
-- title.
notStopping :: Text -> [Text] -> [Text]
notStopping title items = folded (counted title items <> ". They do not stop the review.") items

-- | An item's line without its ask: its id, its title and why the report
-- does not give it, or why code cannot tell.
itemLine :: Int -> CheckedItem -> Text
itemLine issue item = itemStart issue item <> itemWhy item

-- | Why the report does not give an item, or why code cannot tell, as its
-- line shows it. The grader's sheet shows it in these words
-- ("Dfreview.Eval.Sheet.Reveal").
itemWhy :: CheckedItem -> Text
itemWhy item = sentence (plain itemReason (fromMaybe "" (checkedWhy item)))

-- | What the grantee is asked to add for an item, as its line and the
-- grader's sheet show it.
askWords :: CheckedItem -> Text
askWords item = sentence (plain 300 (checkedAsk item))

-- | Why the report need not add an item, as its line and the grader's sheet
-- show it: the model's sentence, then the sources of the claims cited for
-- it. When the second read did not confirm all of these, the words say so
-- in the sentence's place.
droppedWords :: Rechecked -> DroppedAsk -> Text
droppedWords rechecked ask = T.stripStart (why <> sourcesEnd (numberedSources rechecked cited))
  where
    cited = droppedClaims ask
    why
      | all (`Map.member` recheckedClaims rechecked) cited = sentence (prose 200 (droppedReason ask))
      | otherwise = sourceChanged

-- | Why the review stopped or went on, and, when the evidence check
-- stopped it, how to start it again by editing the report.
stopLines :: ReviewData -> EvidenceArtifact -> [Text]
stopLines review evidence
  | null (missingItems (evidenceCompleteness evidence)) = []
  | not (evidenceStop evidence) = ["The review continued even though evidence is missing, because " <> reason <> "."]
  | otherwise =
      [ "The review stopped before checking the acceptance criteria."
      , "Edit the delivery report and the check runs again. The grantee has "
          <> plural (reviewDailyRuns review) "run"
          <> " a day, edits included. A "
          <> whoCanVerify (startChampions start)
          <> " can continue the review without these with `/verify`."
      ]
  where
    start = reviewStart review
    run = startRun start
    -- Only these runs go on ('Dfreview.Trigger'): a measurement, a run
    -- dispatched by hand that nobody in the grantee set started, and the
    -- `/verify` or start label of a listed reviewer or a champion.
    reason
      | runMode run == Measure = "it is a measurement run"
      | runTrigger run == ByManual = maybe "it was started by hand" (<> " started it by hand") starter
      | otherwise = standing <> maybe "" (\login -> ", " <> login <> ",") starter <> " started it"
    starter = code <$> runStarter run
    standing
      | any (isChampion (startChampions start)) (runStarter run) = "the milestone's champion"
      | otherwise = "a listed reviewer"
