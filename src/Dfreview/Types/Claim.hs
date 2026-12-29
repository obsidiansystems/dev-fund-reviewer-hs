-- | A claim is a location. The model never states a fact directly: it says
-- where the fact can be read, code opens that place, and what code reads
-- there becomes the fact ("Dfreview.Verify.Claims").
module Dfreview.Types.Claim
  ( Ecosystem (..)
  , ecosystemName
  , PackageVersion (..)
  , SpecDoc (..)
  , Reason (..)
  , reasonCode
  , reasonWords
  , notVerifiable
  , isRunLimit
  , ClaimInput (..)
  , claimType
  , claimIdOf
  , quotedPage
  , Trust (..)
  , Standing (..)
  , VerifiedClaim (..)
  , isReportText
  , reasonOf
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, genericParseJSON, genericToJSON, object, withObject, withText, (.!=), (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (canonicalJson, enumOptions, recordOptions, sha1Hex)
import GHC.Generics (Generic)

-- | A package registry.
data Ecosystem = Npm | Crates | Pypi
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Ecosystem where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Ecosystem where parseJSON = genericParseJSON (enumOptions "" '-')

-- | The registry's name as the comment writes it.
ecosystemName :: Ecosystem -> Text
ecosystemName = \case
  Npm -> "npm"
  Crates -> "crates.io"
  Pypi -> "PyPI"

-- | One version of a package on its registry, as the report or a claim of
-- the model names it, or as the milestone promises it.
data PackageVersion = PackageVersion
  { packageEcosystem :: Ecosystem
  , packageName :: Text
  , packageVersion :: Text
  }
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON PackageVersion where toJSON = genericToJSON (recordOptions "package")
instance FromJSON PackageVersion where parseJSON = genericParseJSON (recordOptions "package")

-- | The two texts that say what the milestone promised.
data SpecDoc = IssueBody | ProposalText
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON SpecDoc where
  toJSON = \case
    IssueBody -> "issue"
    ProposalText -> "proposal"

instance FromJSON SpecDoc where
  parseJSON = withText "SpecDoc" $ \case
    "issue" -> pure IssueBody
    "proposal" -> pure ProposalText
    other -> fail ("unknown spec source " <> T.unpack other)

-- | Why something could not be verified.
data Reason
  = -- | The step needs a physical device, such as a hardware wallet.
    NeedsDevice
  | -- | The step needs TestNet, DevNet or MainNet.
    NeedsSharedNetwork
  | -- | The bot tried the step on its LocalNet and could not run it.
    LocalnetFailed
  | -- | The step needs what the review's LocalNet does not have.
    LocalnetLacks
  | -- | The step needs credentials the review does not have.
    NeedsCredentials
  | -- | The code is in a repository the review cannot read, or the report
    -- names none.
    PrivateRepository
  | -- | The step needs data that is not public.
    PrivateData
  | -- | A page shows a login or a bot check instead of its content.
    LoginOrBotWall
  | -- | Only a person with a browser can read or watch it: a page that needs
    -- scripts, a recording or a picture.
    NeedsBrowser
  | -- | Usage and affiliation are not assessed.
    UsageOrAffiliation
  | -- | The review searched and did not find it.
    NotFoundAfterSearch
  | -- | The review has no result of the run: the test host was down, or
    -- its result was not signed for this review.
    RunNotAvailable
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

-- | The code the model writes and reads back: @NEEDS_DEVICE@.
reasonCode :: Reason -> Text
reasonCode = T.toUpper . T.pack . snake . show
  where
    snake [] = []
    snake (c : cs) = c : concatMap (\x -> if x `elem` ['A' .. 'Z'] then ['_', x] else [x]) cs

-- | The reason as the comment writes it.
reasonWords :: Reason -> Text
reasonWords = \case
  NeedsDevice -> "needs a device"
  NeedsSharedNetwork -> "needs TestNet, DevNet or MainNet"
  LocalnetFailed -> "the LocalNet step could not run"
  LocalnetLacks -> "the review's LocalNet lacks what the step needs"
  NeedsCredentials -> "needs credentials"
  PrivateRepository -> "no repository that the review can read"
  PrivateData -> "private data"
  LoginOrBotWall -> "behind a login or a bot wall"
  NeedsBrowser -> "only a person with a browser can read or watch it"
  UsageOrAffiliation -> "usage and affiliation are not assessed"
  NotFoundAfterSearch -> "not found after a search"
  RunNotAvailable -> "the review could not run what it needs"

-- | What a claim that could not be verified says, with the reason as its
-- code for the model or in words for a reader.
notVerifiable :: Text -> Text
notVerifiable reason = "not verifiable: " <> reason

instance ToJSON Reason where toJSON = toJSON . reasonCode

instance FromJSON Reason where
  parseJSON = withText "Reason" $ \code ->
    maybe (fail ("unknown reason " <> T.unpack code)) pure (find ((== code) . reasonCode) [minBound .. maxBound])

-- | Reasons that say what the review itself could not run. They describe
-- the review's limits, never a shortfall of the delivery.
isRunLimit :: Reason -> Bool
isRunLimit r = r `elem` [RunNotAvailable, LocalnetFailed, LocalnetLacks]

-- | Where a fact can be read. Line numbers start at 1 and ranges include
-- both ends.
data ClaimInput
  = -- | Lines of a file at the delivered commit: repository, path, first and last line.
    TextAtRef Text FilePath Int Int
  | -- | Whether a path is in the delivered commit: repository, path, present.
    FileAtRef Text FilePath Bool
  | -- | Whether a name occurs anywhere in the delivered code: repository, name, present.
    NameAtRef Text Text Bool
  | -- | Whether a registry has a version of a package: ecosystem, package,
    -- version, present. An empty version stands for the package itself.
    PackageAtDate Ecosystem Text Text Bool
  | -- | Whether a repository has a release or tag: repository, tag, present.
    ReleaseAtDate Text Text Bool
  | -- | The outcome of a run in the test environment, by its id.
    RunResult Text
  | -- | Lines of a run's log: run id, first and last line.
    RunLines Text Int Int
  | -- | A quote on a web page: address, quote.
    UrlText Text Text
  | -- | A quote on a web page that is itself what an item asks for, such as a
    -- hosted manual, or on another project's page that shows an integration or
    -- a use: address, quote.
    DeliveredPage Text Text
  | -- | Lines of the delivery report or of another comment of the grantee's:
    -- comment id (0 is the issue body), first and last line.
    ReportText Int Int Int
  | -- | Lines of a comment that another account posted on the issue before
    -- the report: comment id, first and last line.
    CommentText Int Int Int
  | -- | Lines of the issue body or the proposal.
    SpecText SpecDoc Int Int
  | -- | A value in a Scan answer: request path, JSON pointer.
    ScanFact Text Text
  | -- | A code check, by its finding id.
    CodeCheck Text
  | -- | Why the item cannot be verified, with the ids of the searches made.
    NotVerifiable Reason [Text]
  deriving stock (Eq, Show, Generic)

-- | The name the model and the comment use for a kind of claim.
claimType :: ClaimInput -> Text
claimType = \case
  TextAtRef{} -> "TEXT_AT_REF"
  FileAtRef{} -> "FILE_AT_REF"
  NameAtRef{} -> "NAME_AT_REF"
  PackageAtDate{} -> "PACKAGE_AT_DATE"
  ReleaseAtDate{} -> "RELEASE_AT_DATE"
  RunResult{} -> "RUN_RESULT"
  RunLines{} -> "RUN_LINES"
  UrlText{} -> "URL_TEXT"
  DeliveredPage{} -> "DELIVERED_PAGE"
  ReportText{} -> "REPORT_TEXT"
  CommentText{} -> "COMMENT_TEXT"
  SpecText{} -> "SPEC_TEXT"
  ScanFact{} -> "SCAN_FACT"
  CodeCheck{} -> "CODE_CHECK"
  NotVerifiable{} -> "NOT_VERIFIABLE"

instance ToJSON ClaimInput where
  toJSON input = object (("type" .= claimType input) : fields)
    where
      fields = case input of
        TextAtRef repo path from to -> ["repo" .= repo, "path" .= path, "start_line" .= from, "end_line" .= to]
        FileAtRef repo path present -> ["repo" .= repo, "path" .= path, "present" .= present]
        NameAtRef repo name present -> ["repo" .= repo, "name" .= name, "present" .= present]
        PackageAtDate eco name version present -> ["ecosystem" .= eco, "name" .= name, "version" .= version, "present" .= present]
        ReleaseAtDate repo tag present -> ["repo" .= repo, "tag" .= tag, "present" .= present]
        RunResult run -> ["run_id" .= run]
        RunLines run from to -> ["run_id" .= run, "start_line" .= from, "end_line" .= to]
        UrlText url quote -> ["url" .= url, "quote" .= quote]
        DeliveredPage url quote -> ["url" .= url, "quote" .= quote]
        ReportText comment from to -> ["comment" .= comment, "start_line" .= from, "end_line" .= to]
        CommentText comment from to -> ["comment" .= comment, "start_line" .= from, "end_line" .= to]
        SpecText doc from to -> ["source" .= doc, "start_line" .= from, "end_line" .= to]
        ScanFact path pointer -> ["path" .= path, "pointer" .= pointer]
        CodeCheck finding -> ["finding" .= finding]
        NotVerifiable reason searched -> ["reason" .= reason, "searched" .= searched]

instance FromJSON ClaimInput where
  parseJSON = withObject "ClaimInput" $ \o -> do
    kind <- o .: "type" :: Parser Text
    case kind of
      "TEXT_AT_REF" -> TextAtRef <$> o .: "repo" <*> o .: "path" <*> o .: "start_line" <*> o .: "end_line"
      "FILE_AT_REF" -> FileAtRef <$> o .: "repo" <*> o .: "path" <*> o .: "present"
      "NAME_AT_REF" -> NameAtRef <$> o .: "repo" <*> o .: "name" <*> o .: "present"
      -- a claim written before absence could be cited has no such field
      "PACKAGE_AT_DATE" -> PackageAtDate <$> o .: "ecosystem" <*> o .: "name" <*> o .: "version" <*> o .:? "present" .!= True
      "RELEASE_AT_DATE" -> ReleaseAtDate <$> o .: "repo" <*> o .: "tag" <*> o .: "present"
      "RUN_RESULT" -> RunResult <$> o .: "run_id"
      "RUN_LINES" -> RunLines <$> o .: "run_id" <*> o .: "start_line" <*> o .: "end_line"
      "URL_TEXT" -> UrlText <$> o .: "url" <*> o .: "quote"
      "DELIVERED_PAGE" -> DeliveredPage <$> o .: "url" <*> o .: "quote"
      "REPORT_TEXT" -> ReportText <$> o .: "comment" <*> o .: "start_line" <*> o .: "end_line"
      "COMMENT_TEXT" -> CommentText <$> o .: "comment" <*> o .: "start_line" <*> o .: "end_line"
      "SPEC_TEXT" -> SpecText <$> o .: "source" <*> o .: "start_line" <*> o .: "end_line"
      "SCAN_FACT" -> ScanFact <$> o .: "path" <*> o .: "pointer"
      "CODE_CHECK" -> CodeCheck <$> o .: "finding"
      "NOT_VERIFIABLE" -> NotVerifiable <$> o .: "reason" <*> o .:? "searched" .!= []
      other -> fail ("unknown claim type " <> T.unpack other)

-- | Six hex characters that name a claim. They depend only on the
-- location, so the verify job can check that a claim it is given is the
-- one the verdict cites.
claimIdOf :: ClaimInput -> Text
claimIdOf = T.take 6 . sha1Hex . canonicalJson . (toJSON :: ClaimInput -> Value)

-- | The address of the web page that a claim quotes; 'Nothing' for a claim on
-- any other source.
quotedPage :: ClaimInput -> Maybe Text
quotedPage = \case
  UrlText url _ -> Just url
  DeliveredPage url _ -> Just url
  _ -> Nothing

-- | Whose word a source is.
data Trust
  = -- | Only a third party can write it: a registry's record, GitHub's own
    -- times, a page of a known third party, Scan.
    Independent
  | -- | The bot produced it: a run in the test environment, a code check.
    Harness
  | -- | The team wrote it or could have: the report, their repository's
    -- pages, an issue, a wiki.
    Grantee
  | -- | Any other web page, and a comment by an account that the review does
    -- not know.
    Web
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Trust where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Trust where parseJSON = genericParseJSON (enumOptions "" '-')

-- | What a confirmed claim can do for a verdict. The claim checker sets it
-- when it opens the source, and the verdict rules go by it.
data Standing
  = -- | A fact the bot read or ran itself, at a time the team cannot
    -- choose. For a page that is itself what an item asks for, it is that
    -- the bot read the quoted words there on the day of the review. Only
    -- such a fact can support a Met verdict.
    Observed
  | -- | The source shows a failure: a check that did not pass, a run that
    -- failed, a version published after the report.
    Failed
  | -- | Somebody's word, or the promise itself. It shows what was said,
    -- not that it is true.
    Stated
  | -- | A @NOT_VERIFIABLE@ claim.
    Unverifiable
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)

instance ToJSON Standing where toJSON = genericToJSON (enumOptions "" '-')
instance FromJSON Standing where parseJSON = genericParseJSON (enumOptions "" '-')

-- | A claim that code has opened and confirmed.
data VerifiedClaim = VerifiedClaim
  { claimId :: Text
  , claimInput :: ClaimInput
  , claimTrust :: Trust
  , claimStanding :: Standing
  , claimSummary :: Text
  -- ^ One line: what code read there.
  , claimQuote :: Maybe Text
  -- ^ The text code read, cut to a length a comment can hold.
  , claimSources :: [Text]
  -- ^ Addresses a reader can open to see the same thing, or the words
  -- that name a run, a Scan answer or a code check without an address.
  -- Of these the comment links only web addresses, never those words.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON VerifiedClaim where toJSON = genericToJSON (recordOptions "claim")
instance FromJSON VerifiedClaim where parseJSON = genericParseJSON (recordOptions "claim")

-- | Whether a claim cites lines of the delivery report or of another
-- comment of the grantee's.
isReportText :: VerifiedClaim -> Bool
isReportText claim = case claimInput claim of
  ReportText{} -> True
  _ -> False

-- | Why a claim says that something could not be verified. A claim that
-- names a source has no such reason.
reasonOf :: VerifiedClaim -> Maybe Reason
reasonOf claim = case claimInput claim of
  NotVerifiable reason _ -> Just reason
  _ -> Nothing
