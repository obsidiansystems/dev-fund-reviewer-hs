-- | The bot's settings that do not depend on a pull request: where its
-- instruction folders are, the fixed names it uses, and how it reads the
-- @config/@ files of the board, the third parties and the test host's keys.
-- The limits, the model prices and the rules have modules of their own.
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

    -- * Reading @config/@ files
  , loadJson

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
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Json (readJsonFile, recordOptions)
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

-- | A JSON file of the bot's repository, decoded.
loadJson :: FromJSON a => Root -> FilePath -> IO a
loadJson root path = readJsonFile (rootFile root path) >>= either (fail . T.unpack) pure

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
-- pages only a third party can write. Every other page that only tells
-- about the work is the grantee's word, so a third party missing here gives
-- Can't verify, never Met.
data ThirdParties = ThirdParties
  { thirdPartyOwners :: [Text]
  , thirdPartyHosts :: [Text]
  , thirdPartyEveryPath :: [Text]
  -- ^ The hosts among them that answer every path with their home page.
  }
  deriving stock (Eq, Show)

instance FromJSON ThirdParties where
  parseJSON = withObject "third parties" $ \o -> do
    owners <- o .: "github" >>= mapM (fmap T.toLower . (.: "owner"))
    hosts <- o .: "hosts" >>= mapM (\e -> (,) . T.toLower <$> e .: "host" <*> e .:? "everyPath" .!= False)
    pure ThirdParties{thirdPartyOwners = owners, thirdPartyHosts = map fst hosts, thirdPartyEveryPath = [host | (host, True) <- hosts]}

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

newtype HostKeys = HostKeys {getHostKeys :: [HostKey]}

instance FromJSON HostKeys where
  parseJSON = withObject "test host keys" $ \o -> do
    keys <- o .:? "keys" .!= []
    HostKeys <$> mapM hostKey keys
    where
      hostKey k = do
        ident <- k .: "id"
        publicKey <- k .: "publicKey"
        pure HostKey{hostKeyId = ident, hostKeyPublicKey = publicKey}

-- | The keys a review accepts a test result from. With none, a review on
-- GitHub uses no build or test result.
loadHostKeys :: Root -> IO [HostKey]
loadHostKeys root = getHostKeys <$> loadJson root "config/test-host.json"
