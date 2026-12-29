-- | Step 2 of the grader's sheet, the reveal: the bot's lines to judge,
-- written only from a step 1 that is complete, with step 1's sha256, so
-- the grader's first verdict cannot change after the reveal
-- (eval/METHOD.md section 7).
module Dfreview.Eval.Sheet.Reveal
  ( Judgment (..)
  , LineKind (..)
  , BotLine (..)
  , JudgedLine (..)
  , Step2 (..)
  , revealSheetName
  , revealSheetVersion
  , revealSheet
  , revealTime
  , botLines
  , verdictLines
  , evidenceLines
  , gateLines
  , checkLines
  , linesHash
  , revealHash
  , orderProblem
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Containers.ListUtils (nubOrd)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Eval.Run (EvalRecord (..))
import Dfreview.Eval.Sheet (Step1 (..), step1Gaps, step1Hash)
import Dfreview.Eval.Sheet.Publication (Publication (..))
import Dfreview.Json (digestOfJson, enumOptions, enumParseJSON, enumToJSON, recordOptions)
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Checks (checkGroup, checkWords, listedChecks)
import Dfreview.Post.Render.Criteria (verdictWords)
import Dfreview.Post.Render.Evidence (alsoAskedTitle, askWords, droppedTitle, droppedWords, itemWhy, undecidedTitle)
import Dfreview.Post.Render.Gates (gateWords)
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Text (isoSeconds, showText)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..), droppedAsks)
import Dfreview.Types.Check (Check, findingId)
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), ItemState (..), alsoAskedItems, missingItems, undecidedItems)
import Dfreview.Types.Gate (GateResult (..))
import Dfreview.Types.Milestone (Criterion (..), Spec (..), contextSpec)
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), verdictLabel)
import GHC.Generics (Generic)

-- | How a grader judges a line of the bot.
data Judgment = JudgmentCorrect | JudgmentWrong | JudgmentNotUseful
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Judgment where toJSON = genericToJSON (enumOptions "Judgment" '_')
instance FromJSON Judgment where parseJSON = genericParseJSON (enumOptions "Judgment" '_')

-- | What kind of line of the bot's a grader judges.
data LineKind = VerdictLine | EvidenceLine | GateLine | CheckLine
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

-- | The kind's name, as the sheet writes it.
lineKindName :: LineKind -> Text
lineKindName = \case
  VerdictLine -> "verdict"
  EvidenceLine -> "evidence"
  GateLine -> "gate"
  CheckLine -> "check"

instance ToJSON LineKind where toJSON = enumToJSON lineKindName
instance FromJSON LineKind where parseJSON = enumParseJSON "line kind" lineKindName

-- | One line of the bot's output, with the id the comment posts it under.
data BotLine = BotLine
  { botLineId :: Text
  , botLineKind :: LineKind
  , botLineItem :: Maybe Text
  , botLineText :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON BotLine where toJSON = genericToJSON (recordOptions "botLine")
instance FromJSON BotLine where parseJSON = genericParseJSON (recordOptions "botLine")

-- | A revealed line, with what the grader judges it.
data JudgedLine = JudgedLine
  { judgedLineId :: Text
  , judgedLineKind :: LineKind
  , judgedLineItem :: Maybe Text
  , judgedLineText :: Text
  , judgedLineJudgment :: Maybe Judgment
  , judgedLineNote :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON JudgedLine where toJSON = genericToJSON (recordOptions "judgedLine")
instance FromJSON JudgedLine where parseJSON = genericParseJSON (recordOptions "judgedLine")

-- | Step 2 of the sheet: the bot's lines to judge, and the hash of the
-- step 1 they were revealed from. It is written only from a step 1 that is
-- complete; the grader fills the judgments in after.
data Step2 = Step2
  { step2Sheet :: Text
  , step2Version :: Int
  , step2Issue :: Int
  , step2Step1Sha256 :: Text
  , step2Publication :: Publication
  -- ^ The comment that held step 1's sha256 before the reveal.
  , step2LinesSha256 :: Text
  , step2RevealedAt :: Text
  , step2Flags :: [Text]
  , step2RevealSha256 :: Text
  , step2Lines :: [JudgedLine]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Step2 where toJSON = genericToJSON (recordOptions "step2")
instance FromJSON Step2 where parseJSON = genericParseJSON (recordOptions "step2")

-- | The 'step2Sheet' of a reveal.
revealSheetName :: Text
revealSheetName = "reveal"

-- | The 'step2Version' of a reveal.
revealSheetVersion :: Int
revealSheetVersion = 1

-- | The hash of revealed lines, judgments left out.
linesHash :: [BotLine] -> Text
linesHash = digestOfJson

-- | The hash of what a reveal recorded: the milestone, the hash of step 1
-- and where it was published, the hash of the lines, the time of the
-- reveal and the flags as step 2 holds them. The grader's judgments and
-- notes are no part of it.
revealHash :: Step2 -> Text
revealHash s = digestOfJson (step2Issue s, step2Step1Sha256 s, step2Publication s, step2LinesSha256 s, step2RevealedAt s, step2Flags s)

-- | Why a step 2's step 1 is not the one it was revealed from; 'Nothing'
-- when it is. The scorer asks this wherever it reads a step 2: the first
-- verdict cannot change after the reveal.
orderProblem :: Step1 -> Step2 -> Maybe Text
orderProblem s1 s2
  | step2Step1Sha256 s2 /= step1Hash s1 =
      Just
        ( "step 1 of "
            <> showText (step1Issue s1)
            <> " is not the one step 2 was revealed from (sha256 "
            <> step1Hash s1
            <> ", step 2 names "
            <> step2Step1Sha256 s2
            <> "): step 1 changed after the reveal"
        )
  | otherwise = Nothing

-- | Step 2 from a complete step 1, where its hash was published, and the
-- result, revealed at a time. It refuses an incomplete step 1, so the
-- bot's lines stay hidden until the grader's own verdicts are in, and a
-- hash that was not public before the reveal.
revealSheet :: Step1 -> Publication -> EvalRecord -> UTCTime -> [Text] -> Either Text Step2
revealSheet s1 publication rec now flags
  | not (null gaps) =
      Left
        ( "step 1 of "
            <> showText (step1Issue s1)
            <> " is not complete, so the bot's lines stay hidden:\n  "
            <> T.intercalate "\n  " gaps
        )
  | step1Issue s1 /= recordIssue rec =
      Left ("step 1 is of " <> showText (step1Issue s1) <> ", the result is of " <> showText (recordIssue rec))
  | publicationAt publication >= now =
      Left ("the comment " <> publicationUrl publication <> " was posted or last edited at " <> T.pack (show (publicationAt publication)) <> ", not before this reveal")
  | otherwise = Right recorded{step2RevealSha256 = revealHash recorded}
  where
    gaps = step1Gaps s1
    revealedLines = botLines rec
    recorded =
      Step2
        { step2Sheet = revealSheetName
        , step2Version = revealSheetVersion
        , step2Issue = recordIssue rec
        , step2Step1Sha256 = step1Hash s1
        , step2Publication = publication
        , step2LinesSha256 = linesHash revealedLines
        , step2RevealedAt = revealTime now
        , step2Flags = sort (nubOrd flags)
        , step2RevealSha256 = ""
        , step2Lines =
            [ JudgedLine
                { judgedLineId = botLineId l
                , judgedLineKind = botLineKind l
                , judgedLineItem = botLineItem l
                , judgedLineText = botLineText l
                , judgedLineJudgment = Nothing
                , judgedLineNote = ""
                }
            | l <- revealedLines
            ]
        }

-- | The time of a reveal as step 2 holds it: in whole seconds, with Z.
-- Not 'Dfreview.Eval.Frame.formatInstant', which keeps a fraction of a
-- second: a reveal recorded so would hash differently.
revealTime :: UTCTime -> Text
revealTime = isoSeconds

-- | Every line of the bot's output a grader judges: verdicts and
-- heads-ups, the evidence items the comment lists, with the criteria it
-- names under EC-G2, the gates, and the code checks. Each text is one
-- line, as the comment shows it.
botLines :: EvalRecord -> [BotLine]
botLines rec =
  verdictLines posted
    <> evidenceLines posted (recordChecks rec) (recordEvidence rec)
    <> gateLines (maybe [] checksGates (recordChecks rec))
    <> checkLines (listedChecks (recordEvidence rec) (recheckedChecks posted))
  where
    posted = postedOf rec

-- | A line for each verdict and heads-up the verify job posted.
verdictLines :: Rechecked -> [BotLine]
verdictLines posted =
  [ BotLine
      { botLineId = "verdict:" <> verdictItem v
      , botLineKind = VerdictLine
      , botLineItem = Just (verdictItem v)
      , botLineText = verdictLabel (verdictVerdict v) <> ". " <> verdictWords posted v
      }
  | v <- recheckedVerdicts posted
  ]

-- | The items the comment's evidence check lists, in its order: those
-- missing that stop the review, under EC-G2 the criteria with no evidence
-- (read from the checks), then those it can't verify, then those of its
-- folds, missing and not stopping it, not decided or dropped; none where no
-- report was found, or without an evidence check.
evidenceLines :: Rechecked -> Maybe StaticAnalysisArtifact -> Maybe EvidenceArtifact -> [BotLine]
evidenceLines posted checks = \case
  Nothing -> []
  Just evidence
    | completenessNoReport completeness -> []
    | otherwise ->
        concatMap missingLines (missingItems completeness)
          <> [evidenceLine (checkedId item) (itemText item "can't verify") | item <- completenessItems completeness, checkedState item == CantVerify]
          <> [inFold alsoAskedTitle item (askText item "missing; it does not stop the review") | item <- alsoAskedItems completeness]
          <> [inFold undecidedTitle item (askText item "not decided") | item <- undecidedItems completeness]
          <> [inFold droppedTitle item (itemText item "need not be added" <> " " <> droppedWords posted claims) | (item, claims) <- droppedAsks evidence]
    where
      completeness = evidenceCompleteness evidence
      -- the words are escaped and cut as the comment shows them ('plain')
      missingLines item =
        evidenceLine (checkedId item) (askText item "missing")
          : [ evidenceLine
                ("EC-G2|" <> criterionId criterion)
                (criterionId criterion <> ", \"" <> plain 120 (criterionText criterion) <> "\": " <> sentence (plain 200 (fromMaybe "" (criterionEvidenceWhy found))))
            | checkedId item == "EC-G2"
            , criterion <- maybe [] (specCriteria . contextSpec . checksContext) checks
            , found <- completenessCriteria completeness
            , criterionEvidenceItem found == criterionId criterion
            , criterionEvidenceState found == NoEvidence
            ]
  where
    inFold title item text = evidenceLine (checkedId item) (title <> ". " <> text)
    askText item state = itemText item state <> " " <> askWords item
    itemText item state = T.stripEnd (plain 160 (checkedTitle item) <> ": " <> state <> ". " <> itemWhy item)
    evidenceLine ident text = BotLine{botLineId = "evidence:" <> ident, botLineKind = EvidenceLine, botLineItem = Just ident, botLineText = text}

-- | A line for each gate.
gateLines :: [GateResult] -> [BotLine]
gateLines gates =
  [ BotLine
      { botLineId = "gate:" <> gateId g
      , botLineKind = GateLine
      , botLineItem = Just (gateId g)
      , botLineText = gateWords g
      }
  | g <- gates
  ]

-- | A line for each code check, after its group, which the comment gives
-- in the headings above its line.
checkLines :: [Check] -> [BotLine]
checkLines checks =
  [ BotLine
      { botLineId = "check:" <> findingId c
      , botLineKind = CheckLine
      , botLineItem = Nothing
      , botLineText = checkGroup c <> ". " <> checkWords c
      }
  | c <- checks
  ]

-- | What the verify job posted, which the comment's lines are made from:
-- the verdicts, the claims its second read confirmed and the code checks. A
-- line does not use what that read dropped, which is not posted.
postedOf :: EvalRecord -> Rechecked
postedOf rec =
  Rechecked
    { recheckedVerdicts = maybe [] assessmentVerdicts assessment
    , recheckedClaims = Map.fromList [(claimId c, c) | c <- maybe [] assessmentClaims assessment]
    , recheckedDropped = []
    , recheckedChecks = maybe [] checksChecks (recordChecks rec)
    }
  where
    assessment = recordAssessment rec
