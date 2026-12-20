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
  , revealSheet
  , botLines
  , linesHash
  , revealHash
  , orderProblem
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON, withText)
import Data.List (nub, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Dfreview.Eval.Run (EvalRecord (..), evalRecordIssue)
import Dfreview.Eval.Sheet (Step1 (..), shortText, step1Gaps, step1Hash)
import Dfreview.Eval.Sheet.Publication (Publication (..))
import Dfreview.Json (digestOfJson, enumOptions, recordOptions)
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Criteria (verdictWords)
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Types.Artifacts (EvidenceArtifact (..), StaticAnalysisArtifact (..))
import Dfreview.Types.Check (Check (..), Status (..), findingId)
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), CriterionEvidence (..), CriterionState (..), ItemState (..), missingItems)
import Dfreview.Types.Gate (GateResult (..), levelWord)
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

instance ToJSON LineKind where
  toJSON = \case
    VerdictLine -> "verdict"
    EvidenceLine -> "evidence"
    GateLine -> "gate"
    CheckLine -> "check"

instance FromJSON LineKind where
  parseJSON = withText "LineKind" $ \case
    "verdict" -> pure VerdictLine
    "evidence" -> pure EvidenceLine
    "gate" -> pure GateLine
    "check" -> pure CheckLine
    other -> fail ("unknown line kind " <> T.unpack other)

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
            <> T.pack (show (step1Issue s1))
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
            <> T.pack (show (step1Issue s1))
            <> " is not complete, so the bot's lines stay hidden:\n  "
            <> T.intercalate "\n  " gaps
        )
  | step1Issue s1 /= evalRecordIssue rec =
      Left ("step 1 is of " <> T.pack (show (step1Issue s1)) <> ", the result is of " <> T.pack (show (evalRecordIssue rec)))
  | publicationAt publication >= now =
      Left ("the comment " <> publicationUrl publication <> " was posted or last edited at " <> T.pack (show (publicationAt publication)) <> ", not before this reveal")
  | otherwise = Right recorded{step2RevealSha256 = revealHash recorded}
  where
    gaps = step1Gaps s1
    revealedLines = botLines rec
    recorded =
      Step2
        { step2Sheet = "reveal"
        , step2Version = 1
        , step2Issue = evalRecordIssue rec
        , step2Step1Sha256 = step1Hash s1
        , step2Publication = publication
        , step2LinesSha256 = linesHash revealedLines
        , step2RevealedAt = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now)
        , step2Flags = sort (nub flags)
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

-- | Every line of the bot's output a grader judges: verdicts and
-- heads-ups, the evidence items the comment lists, with the criteria it
-- names under EC-G2, the gates, and the code checks. Each text is one
-- line, as the comment shows it.
botLines :: EvalRecord -> [BotLine]
botLines rec =
  maybe [] verdictLines (recordAssessment rec)
    <> evidenceLines
    <> gateLines
    <> checkLines
  where
    verdictLines assessment =
      [ BotLine
          { botLineId = "verdict:" <> verdictItem v
          , botLineKind = VerdictLine
          , botLineItem = Just (verdictItem v)
          , botLineText = verdictText assessment v
          }
      | v <- assessmentVerdicts assessment
      ]
    -- the items the comment's evidence check lists, in its order: those
    -- missing that stop the review, under EC-G2 the criteria with no
    -- evidence, then those it can't verify, then those of its fold, missing
    -- and not stopping it; none where no report was found
    evidenceLines =
      [ line
      | Just evidence <- [recordEvidence rec]
      , let completeness = evidenceCompleteness evidence
      , not (completenessNoReport completeness)
      , line <-
          concatMap (missingLines completeness) (missingItems completeness)
            <> [itemLine item "can't verify" | item <- completenessItems completeness, checkedState item == CantVerify]
            <> [itemLine item "missing; it does not stop the review" | item <- completenessItems completeness, checkedState item == Missing, not (checkedBlocks item)]
      ]
    -- the words are escaped and cut as the comment shows them ('plain')
    missingLines completeness item =
      evidenceLine
        (checkedId item)
        (plain 160 (checkedTitle item) <> ": missing." <> maybe "" (\w -> " " <> sentence (plain 400 w)) (checkedWhy item) <> " " <> sentence (plain 300 (checkedAsk item)))
        : [ evidenceLine
              ("EC-G2|" <> criterionId criterion)
              (criterionId criterion <> ", \"" <> plain 120 (criterionText criterion) <> "\": " <> sentence (plain 200 (fromMaybe "" (criterionEvidenceWhy found))))
          | checkedId item == "EC-G2"
          , criterion <- maybe [] (specCriteria . contextSpec . checksContext) (recordChecks rec)
          , found <- completenessCriteria completeness
          , criterionEvidenceItem found == criterionId criterion
          , criterionEvidenceState found == NoEvidence
          ]
    itemLine item state = evidenceLine (checkedId item) (plain 160 (checkedTitle item) <> ": " <> state <> "." <> maybe "" (\w -> " " <> sentence (plain 300 w)) (checkedWhy item))
    evidenceLine ident text = BotLine{botLineId = "evidence:" <> ident, botLineKind = EvidenceLine, botLineItem = Just ident, botLineText = text}
    gateLines =
      [ BotLine
          { botLineId = "gate:" <> gateId g
          , botLineKind = GateLine
          , botLineItem = Just (gateId g)
          , botLineText = gateTitle g <> ": " <> levelWord (gateLevel g) <> ". " <> shortText (gateSummary g) 300
          }
      | g <- maybe [] checksGates (recordChecks rec)
      ]
    checkLines =
      [ BotLine
          { botLineId = "check:" <> findingId c
          , botLineKind = CheckLine
          , botLineItem = Nothing
          , botLineText = checkRule c <> " " <> statusWord (checkStatus c) <> ": " <> shortText (checkSubject c) 300 <> ". " <> shortText (checkDetail c) 300
          }
      | c <- maybe [] checksChecks (recordChecks rec)
      ]
    statusWord = \case
      Pass -> "pass"
      Fail -> "fail"
      Unverified -> "unverified"

-- | A verdict's line as the comment shows it after the criterion: its
-- label and the comment's own words for it, made from what the verify job
-- posted: the verdicts and the claims its second read confirmed. The
-- words do not use what that read dropped, which is not posted.
verdictText :: Assessment -> ItemVerdict -> Text
verdictText assessment v = verdictLabel (verdictVerdict v) <> ". " <> verdictWords posted v
  where
    posted =
      Rechecked
        { recheckedVerdicts = assessmentVerdicts assessment
        , recheckedClaims = Map.fromList [(claimId c, c) | c <- assessmentClaims assessment]
        , recheckedDropped = []
        }
