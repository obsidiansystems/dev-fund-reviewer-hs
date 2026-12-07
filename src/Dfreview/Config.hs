-- | The bot's settings: files under @config/@ and @criteria/@ that change by
-- pull request. This module reads them and nothing else does.
module Dfreview.Config
  ( -- * Where the instruction folders are
    Root (..)
  , findRoot
  , rootFile

    -- * Fixed names
  , fundRepo
  , commentMarker
  , toolVersion
  , disclaimer

    -- * Limits
  , ReviewLimits (..)
  , ReadLimits (..)
  , ContainerLimits (..)
  , TestLimits (..)
  , PassCaps (..)
  , ModelLimits (..)
  , Tolerance (..)
  , Limits (..)
  , loadLimits

    -- * Model prices
  , Price (..)
  , loadPrice
  , costUsd
  , Usage (..)

    -- * The rules of the code checks
  , Rule (..)
  , Rules
  , loadRules
  , ruleOf
  , check

    -- * The board
  , BoardConfig (..)
  , loadBoardConfig

    -- * Third parties
  , ThirdParties (..)
  , loadThirdParties

    -- * The test host's keys
  , HostKey (..)
  , loadHostKeys
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON, withObject, (.!=), (.:), (.:?))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (readJsonFile, recordOptions)
import Dfreview.Types.Check (Check (..), RuleId, Severity (..), Status)
import GHC.Generics (Generic)
import System.Environment (lookupEnv)
import System.FilePath ((</>))

-- | The folder that holds @config/@, @criteria/@, @prompts/@, @knowledge/@
-- and @sandbox/@.
newtype Root = Root FilePath
  deriving stock (Eq, Show)

-- | @DFREVIEW_ROOT@, or the working directory.
findRoot :: IO Root
findRoot = Root . fromMaybe "." <$> lookupEnv "DFREVIEW_ROOT"

-- | A path inside the bot's repository.
rootFile :: Root -> FilePath -> FilePath
rootFile (Root dir) path = dir </> path

-- | The Fund's repository: the only one the bot writes to.
fundRepo :: Text
fundRepo = "canton-foundation/canton-dev-fund"

-- | The first line of the bot's comment. A comment that starts with an
-- HTML comment triggers no command of any other bot.
commentMarker :: Text
commentMarker = "<!-- dev-fund-reviewer -->"

-- | The bot's version, as the comment and the artifacts name it.
toolVersion :: Text
toolVersion = "0.3.0"

-- | The fixed disclaimer of every report.
disclaimer :: Text
disclaimer =
  "Automated output of the Milestone Review Bot. It may contain mistakes. \
  \The reviewers remain responsible for acceptance. This review does not replace an independent audit."

loadJson :: FromJSON a => Root -> FilePath -> IO a
loadJson root path = readJsonFile (rootFile root path) >>= either (fail . T.unpack) pure

-- Limits ---------------------------------------------------------------

data ReviewLimits = ReviewLimits
  { reviewMinutes :: Int
  , reviewRunsPerDay :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ReviewLimits where parseJSON = genericParseJSON (recordOptions "review")

data ReadLimits = ReadLimits
  { readLinksPerReport :: Int
  , readReposPerReport :: Int
  , readBodyBytes :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ReadLimits where parseJSON = genericParseJSON (recordOptions "read")

data ContainerLimits = ContainerLimits
  { containerCpus :: Int
  , containerMemoryGiB :: Int
  , containerPids :: Int
  , containerTmpGiB :: Int
  , containerLogMiB :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ContainerLimits where parseJSON = genericParseJSON (recordOptions "container")

data TestLimits = TestLimits
  { testMinutesPerReview :: Int
  , testMinutesPerStep :: Int
  , testPlannedRuns :: Int
  , testAgentRuns :: Int
  , testContainer :: ContainerLimits
  , testDiskGiB :: Int
  -- ^ The size of the disk all runs of one review share.
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON TestLimits where parseJSON = genericParseJSON (recordOptions "test")

-- | What one model pass may use before it is stopped.
data PassCaps = PassCaps
  { capTurns :: Int
  , capToolCalls :: Int
  , capInputTokens :: Int
  , capOutputTokens :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON PassCaps where parseJSON = genericParseJSON (recordOptions "cap")

data ModelLimits = ModelLimits
  { modelName :: Text
  , modelUsdPerReview :: Double
  , modelMaxOutputTokens :: Int
  -- ^ The longest answer one turn may have.
  , modelContextWindow :: Int
  -- ^ How many tokens the model takes in one request and its answer together.
  , modelPasses :: Map Text PassCaps
  -- ^ By pass: @evidence@, @investigate@, @runs@, @refute@.
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON ModelLimits where parseJSON = genericParseJSON (recordOptions "model")

-- | How far a change to the instructions or the model may lower the eval's
-- results before the eval gate fails it.
data Tolerance = Tolerance
  { toleranceAgreementPoints :: Double
  , toleranceFewerCaught :: Int
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Tolerance where parseJSON = genericParseJSON (recordOptions "tolerance")

-- | @config/limits.json@
data Limits = Limits
  { limitsReview :: ReviewLimits
  , limitsReads :: ReadLimits
  , limitsTestEnvironment :: TestLimits
  , limitsModel :: ModelLimits
  , limitsTolerance :: Tolerance
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Limits where parseJSON = genericParseJSON (recordOptions "limits")

-- | @config/limits.json@.
loadLimits :: Root -> IO Limits
loadLimits root = loadJson root "config/limits.json"

-- Prices ---------------------------------------------------------------

-- | US dollars per million tokens.
data Price = Price
  { priceInput :: Double
  , priceCacheWrite :: Double
  , priceCacheRead :: Double
  , priceOutput :: Double
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Price where parseJSON = genericParseJSON (recordOptions "price")

newtype PriceTable = PriceTable (Map Text Price)

instance FromJSON PriceTable where
  parseJSON = withObject "prices" $ \o -> PriceTable <$> o .: "models"

-- | The price of a model from @config/prices.json@. A model with no price
-- there is never called, so this fails for one.
loadPrice :: Root -> Text -> IO Price
loadPrice root model = do
  PriceTable table <- loadJson root "config/prices.json"
  maybe (fail ("config/prices.json has no price for the model " <> T.unpack model)) pure (Map.lookup model table)

-- | Tokens of one model answer, or of many added up.
data Usage = Usage
  { usageInput :: Int
  , usageCacheWrite :: Int
  , usageCacheRead :: Int
  , usageOutput :: Int
  }
  deriving stock (Eq, Show, Generic)

instance Semigroup Usage where
  a <> b =
    Usage
      { usageInput = usageInput a + usageInput b
      , usageCacheWrite = usageCacheWrite a + usageCacheWrite b
      , usageCacheRead = usageCacheRead a + usageCacheRead b
      , usageOutput = usageOutput a + usageOutput b
      }

instance Monoid Usage where
  mempty = Usage{usageInput = 0, usageCacheWrite = 0, usageCacheRead = 0, usageOutput = 0}

-- | What a model's token usage costs in US dollars at its price.
costUsd :: Price -> Usage -> Double
costUsd price usage =
  ( fromIntegral (usageInput usage) * priceInput price
      + fromIntegral (usageCacheWrite usage) * priceCacheWrite price
      + fromIntegral (usageCacheRead usage) * priceCacheRead price
      + fromIntegral (usageOutput usage) * priceOutput price
  )
    / 1e6

-- Rules ----------------------------------------------------------------

-- | A rule of the code checks, from @criteria/dev-fund.json@.
data Rule = Rule
  { ruleId :: RuleId
  , ruleSeverity :: Severity
  , ruleTitle :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Rule where parseJSON = genericParseJSON (recordOptions "rule")

type Rules = Map RuleId Rule

newtype RuleFile = RuleFile [Rule]

instance FromJSON RuleFile where
  parseJSON = withObject "rules" $ \o -> RuleFile <$> o .: "rules"

-- | The rules of @criteria/dev-fund.json@, by their ids.
loadRules :: Root -> IO Rules
loadRules root = do
  RuleFile rules <- loadJson root "criteria/dev-fund.json"
  pure (Map.fromList [(ruleId r, r) | r <- rules])

-- | The rule with an id, if there is one.
ruleOf :: Rules -> RuleId -> Maybe Rule
ruleOf rules ident = Map.lookup ident rules

-- | A check of a rule, with the rule's severity: @check rules "MS-FILES"
-- Fail "docs/guide.md" "The path is not in the delivered commit."@
check :: Rules -> RuleId -> Status -> Text -> Text -> Check
check rules rule status subject detail =
  Check
    { checkRule = rule
    , checkStatus = status
    , checkSubject = subject
    , checkDetail = detail
    , checkSeverity = maybe Minor ruleSeverity (ruleOf rules rule)
    , checkUrl = Nothing
    , checkLine = Nothing
    , checkCode = Nothing
    , checkAtGuess = False
    , checkTests = Nothing
    }

-- Board ----------------------------------------------------------------

-- | @config/board.json@: the one board and field the bot writes. Names,
-- not ids: every name is resolved on each run, and the bot writes nothing
-- if one does not resolve.
data BoardConfig = BoardConfig
  { boardOrg :: Text
  , boardRepository :: Text
  , boardProjectNumber :: Int
  , boardProjectTitle :: Text
  , boardField :: Text
  , boardTargets :: Map Text Text
  -- ^ By outcome (@evidence-incomplete@, @review-posted@): the Status to set.
  , boardMayChangeFrom :: [Maybe Text]
  -- ^ The bot writes only when the Status is one of these now.
  , boardForbidden :: [Text]
  -- ^ The bot never sets one of these and never moves an item out of one.
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON BoardConfig where parseJSON = genericParseJSON (recordOptions "board")
instance ToJSON BoardConfig where toJSON = genericToJSON (recordOptions "board")

-- | @config/board.json@.
loadBoardConfig :: Root -> IO BoardConfig
loadBoardConfig root = loadJson root "config/board.json"

-- Third parties --------------------------------------------------------

-- | @config/third-parties.json@: the GitHub accounts and web hosts whose
-- pages only a third party can write. Every other page is the grantee's
-- word, so a third party missing here gives Can't verify, never Met.
data ThirdParties = ThirdParties
  { thirdPartyOwners :: [Text]
  , thirdPartyHosts :: [Text]
  }
  deriving stock (Eq, Show)

instance FromJSON ThirdParties where
  parseJSON = withObject "third parties" $ \o -> do
    owners <- o .: "github" >>= mapM (\e -> T.toLower <$> e .: "owner")
    hosts <- o .: "hosts" >>= mapM (\e -> T.toLower <$> e .: "host")
    pure ThirdParties{thirdPartyOwners = owners, thirdPartyHosts = hosts}

-- | @config/third-parties.json@.
loadThirdParties :: Root -> IO ThirdParties
loadThirdParties root = loadJson root "config/third-parties.json"

-- Host keys ------------------------------------------------------------

-- | A public key of the test host, from @config/test-host.json@.
data HostKey = HostKey
  { hostKeyId :: Text
  , hostKeyPublicKey :: Text
  -- ^ The 32 bytes of an Ed25519 public key, in base64.
  }
  deriving stock (Eq, Show)

newtype HostKeys = HostKeys [HostKey]

instance FromJSON HostKeys where
  parseJSON = withObject "test host keys" $ \o -> do
    keys <- o .:? "keys" .!= []
    HostKeys <$> mapM hostKey keys
    where
      hostKey k = do
        ident <- k .: "id"
        publicKey <- k .: "publicKey"
        pure HostKey{hostKeyId = ident, hostKeyPublicKey = publicKey}

-- | The keys a review accepts a test result from. Empty until the host is
-- set up: a review on GitHub then uses no build or test result.
loadHostKeys :: Root -> IO [HostKey]
loadHostKeys root = do
  HostKeys keys <- loadJson root "config/test-host.json"
  pure keys
