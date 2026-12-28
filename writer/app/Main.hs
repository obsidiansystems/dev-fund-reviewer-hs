-- | @dfreview-write@: the writer's command line. The token is the GitHub
-- App's installation token, read from @GH_TOKEN@; the writer refuses any
-- repository but the Fund's.
module Main (main) where

import Control.Monad (when)
import Data.Maybe (isJust)
import Data.Text qualified as T
import Dfreview.GitHub (GitHub, gitHubWithToken)
import Dfreview.Types.Writes (PublishRecord (..))
import Dfreview.Write.Main (UnlinkedReport (..), writeAck, writePublish, writeStart, writeUnlinked)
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
  , switch
  , (<**>)
  )
import System.Environment (lookupEnv)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

-- | The four commands: the two artifact-driven writes, the reaction to a
-- mark or a command, and the status line for a delivery report by an
-- account not linked to the grant.
data Command
  = Start FilePath
  | Publish FilePath
  | Ack Int
  | Unlinked UnlinkedReport

commandParser :: Parser Command
commandParser =
  subparser
    ( command "start" (info startParser (progDesc "Write start.json's bot comment and reaction, and read the board into board.json for the gates"))
        <> command "publish" (info publishParser (progDesc "Write final.json's comment, cc comment, reaction and board Status, or start.json's body for a failed run"))
        <> command "ack" (info ackParser (progDesc "Add a reaction to a /wrong mark or a /verify command"))
        <> command "unlinked" (info (Unlinked <$> unlinkedParser) (progDesc "Write the status line for a delivery report by an account not linked to the grant"))
    )

startParser :: Parser Command
startParser = Start <$> strOption (long "dir" <> metavar "D" <> help "the run folder")

publishParser :: Parser Command
publishParser = Publish <$> strOption (long "dir" <> metavar "D" <> help "the run folder")

ackParser :: Parser Command
ackParser = Ack <$> option auto (long "comment" <> metavar "C" <> help "the comment id")

unlinkedParser :: Parser UnlinkedReport
unlinkedParser =
  UnlinkedReport
    <$> option auto (long "issue" <> metavar "N" <> help "the issue's number")
    <*> strOption (long "login" <> metavar "L" <> help "the account that posted the report")
    <*> switch (long "linkable" <> help "a listed reviewer's /verify would link the account")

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
  Start dir -> writeStart gh dir >>= mapM_ (putStrLn . T.unpack)
  Publish dir -> do
    record <- writePublish gh dir
    putStrLn ("publish: " <> T.unpack (publishBoard record))
    when (isJust (publishError record)) exitFailure
  Ack ident -> writeAck gh ident >>= putStrLn . T.unpack
  Unlinked report -> writeUnlinked gh report >>= putStrLn . T.unpack
