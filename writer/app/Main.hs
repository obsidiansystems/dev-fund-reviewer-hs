-- | @dfreview-write@: the writer's command line. The token is the GitHub
-- App's installation token, read from @GH_TOKEN@; the writer refuses any
-- repository but the Fund's.
module Main (main) where

import Control.Monad (when)
import Control.Monad.Catch (MonadCatch)
import Control.Monad.IO.Class (MonadIO)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Dfreview.GitHub (GitHub, gitHubWithToken, HasGithubRead, HasGithubWrite)
import Dfreview.Types.Writes (PublishRecord (..))
import Dfreview.Write.Main (writeAck, writePublish, writeStart)
import Options.Applicative
  ( Parser
  , ParserInfo
  , auto
  , command
  , execParser
  , fullDesc
  , header
  , help
  , helper
  , info
  , long
  , metavar
  , option
  , progDesc
  , strOption
  , subparser
  , (<**>)
  )
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | The three commands: the two artifact-driven writes and the reaction to
-- a mark or a command.
data Command
  = Start FilePath
  | Publish FilePath
  | Ack Int

commandParser :: Parser Command
commandParser =
  subparser
    ( command "start" (info startParser (progDesc "Write start.json's bot comment and reaction"))
        <> command "publish" (info publishParser (progDesc "Write final.json's comment, cc comment, reaction and board Status, or start.json's body for a failed run"))
        <> command "ack" (info ackParser (progDesc "Add a reaction to a /wrong mark or a /verify command"))
    )

startParser :: Parser Command
startParser = Start <$> strOption (long "dir" <> metavar "D" <> help "the run folder")

publishParser :: Parser Command
publishParser = Publish <$> strOption (long "dir" <> metavar "D" <> help "the run folder")

ackParser :: Parser Command
ackParser = Ack <$> option auto (long "comment" <> metavar "C" <> help "the comment id")

parserInfo :: ParserInfo Command
parserInfo = info (commandParser <**> helper) (fullDesc <> header "dfreview-write: the Milestone Review Bot's writer")

main :: IO ()
main = do
  chosen <- execParser parserInfo
  token <- lookupEnv "GH_TOKEN"
  case token of
    Just value | not (null value) -> do
      gh <- gitHubWithToken (T.pack value)
      run chosen gh
    _ -> do
      hPutStrLn stderr "dfreview-write: GH_TOKEN is not set, so there is no App token to write with"
      exitFailure

run :: Command -> GitHub -> IO ()
run chosen gh = case chosen of
  Start dir -> (requireAbstract $ writeStart gh dir) >>= mapM_ (putStrLn . T.unpack)
  Publish dir -> do
    record <- requireAbstract $ writePublish gh dir
    putStrLn ("publish: " <> T.unpack (publishBoard record))
    when (isJust (publishError record)) exitFailure
  Ack ident -> (requireAbstract $ writeAck gh ident) >>= putStrLn . T.unpack

requireAbstract :: forall a. (forall m. (Monad m, MonadFail m, MonadCatch m, HasGithubRead m, HasGithubWrite m, MonadIO m) => m a) -> IO a
requireAbstract b = b
