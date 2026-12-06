-- | The grader's sheets, in two steps so the grader's own verdicts cannot
-- lean on the bot's. Step 1 is blind: the criteria and the delivery's
-- links as the bot read them, and nothing of its checks, verdicts or
-- notes. Step 2 reveals the bot's lines, only from a step 1 that is
-- complete, and records step 1's sha256, so the first verdict cannot
-- change after the reveal (eval/METHOD.md section 7).
module Dfreview.Eval.Sheet
  ( -- * Step 1, the blind sheet
    GraderVerdict (..)
  , SheetCriterion (..)
  , Problem (..)
  , SheetLink (..)
  , Step1 (..)
  , BlindInput (..)
  , blindInputOf
  , blindSheet
  , newSalt
  , step1Gaps
  , step1Hash

    -- * Step 2, the reveal
  , Judgment (..)
  , LineKind (..)
  , BotLine (..)
  , JudgedLine (..)
  , Step2 (..)
  , revealSheet
  , botLines
  , linesHash
  , orderProblem
  ) where

import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON, withText)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString qualified as BS
import Data.List (nub, sort)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Dfreview.Eval.Frame (Stratum (..), formatInstant)
import Dfreview.Eval.Run (EvalRecord (..), evalRecordCutoff, evalRecordIssue)
import Dfreview.Json (digestOfJson, enumOptions, recordOptions)
import Dfreview.Markdown (Link (..), links)
import Dfreview.Types.Artifacts (ChecksArtifact (..), EvidenceArtifact (..))
import Dfreview.Types.Check (Check (..), Status (..), findingId)
import Dfreview.Types.Evidence (CheckedItem (..), Completeness (..), ItemState (..))
import Dfreview.Types.Gate (GateResult (..), levelWord)
import Dfreview.Types.Milestone (Context (..), Criterion (..), CriterionKind (..), IssueRef (..), ReportComment (..), Spec (..), SpecSource (..), reportTime)
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..))
import GHC.Generics (Generic)

-- | The grader's own verdict. 'GraderCannotVerify': even the grader cannot
-- decide it from what was shown at the cutoff.
data GraderVerdict = GraderMet | GraderPartly | GraderNotMet | GraderCannotVerify
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON GraderVerdict where toJSON = genericToJSON (enumOptions "Grader" '_')
instance FromJSON GraderVerdict where parseJSON = genericParseJSON (enumOptions "Grader" '_')

-- | One criterion of the sheet, with what the grader fills in. The text is
-- the whole text as the bot read it: a later run is matched to these
-- criteria by it.
data SheetCriterion = SheetCriterion
  { sheetCriterionId :: Text
  , sheetCriterionKind :: Text
  -- ^ @deliverable@, @acceptance@, or @added@ for a criterion the bot's
  -- list missed, which the grader adds as X1, X2, and so on.
  , sheetCriterionText :: Text
  , sheetCriterionLine :: Maybe Int
  , sheetCriterionVerdict :: Maybe GraderVerdict
  , sheetCriterionCheckable :: Maybe Bool
  -- ^ Could the bot have checked it: public sources, the delivered code,
  -- its test environment with LocalNet.
  , sheetCriterionWhy :: Maybe Text
  -- ^ When it could not: why a bot could not.
  , sheetCriterionQualityCall :: Maybe Bool
  -- ^ Deciding it needs a person's quality call, such as how clear the
  -- docs are; a missing document needs none.
  , sheetCriterionNote :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SheetCriterion where toJSON = genericToJSON (recordOptions "sheetCriterion")
instance FromJSON SheetCriterion where parseJSON = genericParseJSON (recordOptions "sheetCriterion")

-- | A problem the reviewers raised before acceptance, on a criterion of
-- the sheet or an item of the evidence checklist.
data Problem = Problem
  { problemTarget :: Text
  , problemNote :: Text
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Problem where toJSON = genericToJSON (recordOptions "problem")
instance FromJSON Problem where parseJSON = genericParseJSON (recordOptions "problem")

-- | A link of the delivery report, with the comment it is in and its line.
data SheetLink = SheetLink
  { sheetLinkUrl :: Text
  , sheetLinkText :: Text
  , sheetLinkComment :: Int
  , sheetLinkLine :: Int
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON SheetLink where toJSON = genericToJSON (recordOptions "sheetLink")
instance FromJSON SheetLink where parseJSON = genericParseJSON (recordOptions "sheetLink")

-- | Step 1 of the sheet: what a grader fills in, on the delivery as the
-- bot was shown it. Nothing of the bot's output is in it.
data Step1 = Step1
  { step1Sheet :: Text
  , step1Version :: Int
  , step1Issue :: Int
  , step1Title :: Text
  , step1Url :: Text
  , step1Cutoff :: Maybe Text
  , step1Stratum :: Maybe Stratum
  , step1CriteriaSource :: Text
  , step1Delivery :: [(Text, Text)]
  -- ^ Each delivery comment's address and time.
  , step1Links :: [SheetLink]
  , step1Criteria :: [SheetCriterion]
  , step1Problems :: Maybe [Problem]
  -- ^ The problems reviewers raised; empty until filled in, and 'Nothing'
  -- when the milestone is not sent back.
  , step1Flags :: [Text]
  , step1Grader :: Text
  , step1RecordedAt :: Text
  , step1Salt :: Text
  -- ^ 32 random bytes in hex, written by the blind sheet. The rest of a
  -- sheet can be guessed, so without the salt the published hash would
  -- give the verdicts away; the sheet and its salt stay with the grader.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Step1 where toJSON = genericToJSON (recordOptions "step1")
instance FromJSON Step1 where parseJSON = genericParseJSON (recordOptions "step1")

-- | What a blind sheet may read of a run record: nothing of the bot's
-- output.
data BlindInput = BlindInput
  { blindIssue :: Int
  , blindTitle :: Text
  , blindUrl :: Text
  , blindCutoff :: Maybe Text
  , blindCriteriaSource :: Text
  , blindCriteria :: [SheetCriterion]
  , blindDelivery :: [(Text, Text, Text)]
  -- ^ Each delivery comment's address, time and body, for its links.
  }
  deriving stock (Eq, Show)

-- | The blind input of a run record. The criteria and the delivery come
-- from the checks artifact, which every job reads; the verdicts and the
-- evidence check's results do not reach the sheet.
blindInputOf :: EvalRecord -> Either Text BlindInput
blindInputOf rec = case recordChecks rec of
  Nothing -> Left ("the run of " <> T.pack (show (evalRecordIssue rec)) <> " left no checks.json; run it again before grading")
  Just checks ->
    let ctx = checksContext checks
        spec = contextSpec ctx
        issue = contextIssue ctx
        source = case specSource spec of
          FromProposal -> "the approved proposal, as the checks job read it"
          FromIssue why -> "the issue body, because " <> why
        criteria =
          [ SheetCriterion
              { sheetCriterionId = criterionId c
              , sheetCriterionKind = kindName (criterionKind c)
              , sheetCriterionText = criterionText c
              , sheetCriterionLine = Just (criterionLine c)
              , sheetCriterionVerdict = Nothing
              , sheetCriterionCheckable = Nothing
              , sheetCriterionWhy = Nothing
              , sheetCriterionQualityCall = Nothing
              , sheetCriterionNote = ""
              }
          | c <- specCriteria spec
          ]
     in Right
          BlindInput
            { blindIssue = evalRecordIssue rec
            , blindTitle = issueRefTitle issue
            , blindUrl = issueRefUrl issue
            , blindCutoff = evalRecordCutoff rec
            , blindCriteriaSource = source
            , blindCriteria = criteria
            , blindDelivery =
                [ (reportUrl d, formatInstant (reportTime d), reportBody d)
                | d <- contextDelivery ctx
                ]
            }
  where
    kindName = \case
      Deliverable -> "deliverable"
      Acceptance -> "acceptance"

-- | The blind sheet: only what a 'BlindInput' holds, with the stratum and
-- the flags the sheet tool worked out.
blindSheet :: Text -> BlindInput -> Maybe Stratum -> [Text] -> Step1
blindSheet salt b stratum flags =
  Step1
    { step1Sheet = "blind"
    , step1Version = 1
    , step1Issue = blindIssue b
    , step1Title = shortText (blindTitle b) 300
    , step1Url = blindUrl b
    , step1Cutoff = blindCutoff b
    , step1Stratum = stratum
    , step1CriteriaSource = blindCriteriaSource b
    , step1Delivery = [(u, t) | (u, t, _) <- blindDelivery b]
    , step1Links =
        [ SheetLink
            { sheetLinkUrl = T.dropWhileEnd (== '/') (linkUrl link)
            , sheetLinkText = shortText (linkLabel link) 200
            , sheetLinkComment = k
            , sheetLinkLine = linkLine link
            }
        | (k, (_, _, body)) <- zip [1 ..] (blindDelivery b)
        , link <- links body
        ]
    , step1Criteria = blindCriteria b
    , step1Problems = if stratum == Just SentBack then Just [] else Nothing
    , step1Flags = sort (nub flags)
    , step1Grader = ""
    , step1RecordedAt = ""
    , step1Salt = salt
    }

-- | 32 random bytes in hex, for a blind sheet's salt.
newSalt :: IO Text
newSalt = do
  bytes <- getRandomBytes 32 :: IO BS.ByteString
  pure (TE.decodeLatin1 (convertToBase Base16 bytes))

-- | What a step 1 still lacks; empty when the grader has filled it in.
-- A sheet without criteria would drop its milestone from agreement, and
-- with it maybe a whole stratum.
step1Gaps :: Step1 -> [Text]
step1Gaps s
  | step1Sheet s /= "blind" || step1Version s /= 1 = ["not a step-1 sheet of dfreview eval sheet blind"]
  | null (step1Criteria s) = ["criteria: none. A milestone has criteria: add the ones the bot did not read as X1, X2, and so on"]
  | otherwise = concatMap criterionGaps (step1Criteria s) <> problemsGaps (step1Problems s)
  where
    criterionGaps c =
      [sheetCriterionId c <> ": no verdict" | isNothing (sheetCriterionVerdict c)]
        <> [sheetCriterionId c <> ": checkable is not set" | isNothing (sheetCriterionCheckable c)]
        <> [sheetCriterionId c <> ": qualityCall is not set" | isNothing (sheetCriterionQualityCall c)]
        <> [ sheetCriterionId c <> ": why is not set, though the criterion is not checkable"
           | sheetCriterionCheckable c == Just False && isNothing (sheetCriterionWhy c)
           ]
    problemsGaps (Just []) = ["problems: none. A sent-back milestone has at least one problem a reviewer raised"]
    problemsGaps _ = []

-- | The sha256 of step 1's canonical JSON, which step 2 records.
step1Hash :: Step1 -> Text
step1Hash = digestOfJson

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
  parseJSON = withText "LineKind" $ \name -> case name of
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

-- | The hash of what a reveal recorded: the milestone, the hash of step 1,
-- the hash of the lines, the time of the reveal and the flags as step 2
-- holds them. The grader's judgments and notes are no part of it.
revealHash :: Int -> Text -> Text -> Text -> [Text] -> Text
revealHash issue step1' lines' revealedAt flags = digestOfJson (issue, step1', lines', revealedAt, flags)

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

-- | Step 2 from a complete step 1 and the result, revealed at a time. It
-- refuses an incomplete step 1, so the bot's lines stay hidden until the
-- grader's own verdicts are in.
revealSheet :: Step1 -> EvalRecord -> UTCTime -> [Text] -> Either Text Step2
revealSheet s1 rec now flags
  | not (null gaps) =
      Left
        ( "step 1 of "
            <> T.pack (show (step1Issue s1))
            <> " is not complete, so the bot's lines stay hidden:\n  "
            <> T.intercalate "\n  " gaps
        )
  | step1Issue s1 /= evalRecordIssue rec =
      Left ("step 1 is of " <> T.pack (show (step1Issue s1)) <> ", the result is of " <> T.pack (show (evalRecordIssue rec)))
  | otherwise =
      Right
        Step2
          { step2Sheet = "reveal"
          , step2Version = 1
          , step2Issue = evalRecordIssue rec
          , step2Step1Sha256 = step1Hash s1
          , step2LinesSha256 = linesHash revealedLines
          , step2RevealedAt = revealedAt
          , step2Flags = shownFlags
          , step2RevealSha256 = revealHash (evalRecordIssue rec) (step1Hash s1) (linesHash revealedLines) revealedAt shownFlags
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
  where
    gaps = step1Gaps s1
    revealedAt = T.pack (formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ" now)
    revealedLines = botLines rec
    shownFlags = sort (nub flags)

-- | Every line of the bot's output a grader judges: verdicts and
-- heads-ups, the evidence check's items, the gates, and the code checks.
-- Each text is one line, as the comment shows it.
botLines :: EvalRecord -> [BotLine]
botLines rec =
  verdictLines (maybe [] assessmentVerdicts (recordAssessment rec))
    <> evidenceLines
    <> gateLines
    <> checkLines
  where
    verdictLines verdicts =
      [ BotLine
          { botLineId = "verdict:" <> verdictItem v
          , botLineKind = VerdictLine
          , botLineItem = Just (verdictItem v)
          , botLineText = shortText (verdictReason v) 400
          }
      | v <- verdicts
      ]
    evidenceLines = case recordEvidence rec of
      Nothing -> []
      Just evidence ->
        [ BotLine
            { botLineId = "evidence:" <> checkedId item
            , botLineKind = EvidenceLine
            , botLineItem = Just (checkedId item)
            , botLineText =
                checkedTitle item
                  <> ": "
                  <> stateWord (checkedState item)
                  <> maybe "" (\w -> ". " <> shortText w 200) (checkedWhy item)
            }
        | item <- completenessItems (evidenceCompleteness evidence)
        ]
    stateWord = \case
      Present -> "given"
      Missing -> "missing"
      NotDecided -> "not decided"
      NotApplicable -> "not asked of this milestone"
      CantVerify -> "can't verify"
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

-- | A text as one line a sheet holds: control characters and runs of
-- white space become one space, and a long text is cut with an ellipsis.
shortText :: Text -> Int -> Text
shortText t n
  | T.length t' <= n = t'
  | otherwise = T.take (n - 1) t' <> "…"
  where
    t' = T.unwords (T.words (T.map (\c -> if c < ' ' then ' ' else c) t))
