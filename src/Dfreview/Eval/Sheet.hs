-- | Step 1 of the grader's sheet, the blind one: the criteria and the
-- delivery's links as the bot read them, and nothing of its checks,
-- verdicts or notes. "Dfreview.Eval.Sheet.Reveal" writes step 2 from a
-- complete step 1 (eval/METHOD.md section 7).
module Dfreview.Eval.Sheet
  ( GraderVerdict (..)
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
  , shortText
  ) where

import Crypto.Random (getRandomBytes)
import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.ByteArray.Encoding (Base (Base16), convertToBase)
import Data.ByteString qualified as BS
import Data.List (nub, sort)
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Eval.Frame (Stratum (..), formatInstant)
import Dfreview.Eval.Run (EvalRecord (..), evalRecordCutoff, evalRecordIssue)
import Dfreview.Json (digestOfJson, enumOptions, recordOptions)
import Dfreview.Markdown (Link (..), links)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), CriterionKind (..), IssueRef (..), ReportComment (..), Spec (..), SpecSource (..), reportTime)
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

-- | A text as one line a sheet holds: control characters and runs of
-- white space become one space, and a long text is cut with an ellipsis.
shortText :: Text -> Int -> Text
shortText t n
  | T.length t' <= n = t'
  | otherwise = T.take (n - 1) t' <> "…"
  where
    t' = T.unwords (T.words (T.map (\c -> if c < ' ' then ' ' else c) t))
