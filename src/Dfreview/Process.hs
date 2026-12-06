-- | Running another program and reading what it printed. Every command is
-- a program name and a list of arguments: nothing here goes through a
-- shell, so no argument is ever read as shell syntax.
module Dfreview.Process
  ( Cmd (..)
  , cmd
  , render
  , Finished (..)
  , run
  , succeeds
  , output
  , must
  , inherit
  , pipeInto
  ) where

import Control.Exception (IOException, try)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Exit (ExitCode (..))
import System.Process
  ( CreateProcess (..)
  , StdStream (..)
  , createProcess
  , proc
  , readCreateProcessWithExitCode
  , waitForProcess
  )
import System.Timeout (timeout)

-- | One command: a program and its arguments.
data Cmd = Cmd
  { cmdProgram :: String
  , cmdArgs :: [String]
  }
  deriving stock (Eq, Show)

-- | A program and its arguments, run without a shell.
cmd :: String -> [String] -> Cmd
cmd = Cmd

-- | The command as one line of text, for messages only. It is never run in
-- this form.
render :: Cmd -> Text
render command = T.unwords (map T.pack (cmdProgram command : cmdArgs command))

-- | How a command ended, and what it printed.
data Finished = Finished
  { finishedExit :: Int
  -- ^ The exit code; 127 when the program could not be started, and 124
  -- when it was ended for taking too long.
  , finishedOut :: Text
  , finishedErr :: Text
  }
  deriving stock (Eq, Show)

-- | Run a query or a short step with no input, and collect its output.
-- A command that takes longer than two minutes is ended and reported as
-- exit code 124, so that a tool that hangs cannot hang this program. A
-- program that cannot be started is reported as exit code 127.
run :: Cmd -> IO Finished
run command = fromMaybe (finishedWith 124 "" "ended after two minutes") <$> timeout (120 * 1_000_000) (runUnbounded command)

-- | 'run' without a time limit.
runUnbounded :: Cmd -> IO Finished
runUnbounded command = do
  result <- try (readCreateProcessWithExitCode (processOf command) "")
  pure $ case result of
    Left (problem :: IOException) -> finishedWith 127 "" (T.pack (show problem))
    Right (code, out, err) -> finishedWith (exitNumber code) (T.pack out) (T.pack err)

-- | A finished program: its exit code, its output and its errors.
finishedWith :: Int -> Text -> Text -> Finished
finishedWith code out err = Finished{finishedExit = code, finishedOut = out, finishedErr = err}

exitNumber :: ExitCode -> Int
exitNumber = \case
  ExitSuccess -> 0
  ExitFailure n -> n

-- | Whether the command exits with 0.
succeeds :: Cmd -> IO Bool
succeeds command = (== 0) . finishedExit <$> run command

-- | What the command printed, without the white space around it, when it
-- exits with 0.
output :: Cmd -> IO (Maybe Text)
output command = do
  finished <- run command
  pure $
    if finishedExit finished == 0
      then Just (T.strip (finishedOut finished))
      else Nothing

-- | Run a command that has to work, however long it takes, and return
-- what it printed. A failure stops the program with the command and what
-- it wrote to standard error.
must :: Cmd -> IO Text
must command = do
  finished <- runUnbounded command
  if finishedExit finished == 0
    then pure (T.strip (finishedOut finished))
    else
      fail . T.unpack $
        render command
          <> " exited with "
          <> T.pack (show (finishedExit finished))
          <> ": "
          <> T.strip (finishedErr finished)

-- | Run a command whose output goes straight to this program's own output,
-- for long steps the operator wants to watch. A failure stops the program.
inherit :: Cmd -> IO ()
inherit command = do
  (_, _, _, process) <- createProcess (processOf command)
  code <- waitForProcess process
  case code of
    ExitSuccess -> pure ()
    ExitFailure n -> fail (T.unpack (render command) <> " exited with " <> show n)

-- | Run the first command with its output as the input of the second, and
-- return what the second printed. Both have to exit with 0.
pipeInto :: Cmd -> Cmd -> IO Text
pipeInto producer consumer = do
  (_, producerOut, _, producerProcess) <- createProcess (processOf producer){std_out = CreatePipe}
  pipe <- maybe (fail (T.unpack (render producer) <> ": no output pipe")) pure producerOut
  (_, consumerOut, _, consumerProcess) <-
    createProcess (processOf consumer){std_in = UseHandle pipe, std_out = CreatePipe}
  printed <- maybe (pure "") TIO.hGetContents consumerOut
  consumerCode <- waitForProcess consumerProcess
  producerCode <- waitForProcess producerProcess
  case (producerCode, consumerCode) of
    (ExitSuccess, ExitSuccess) -> pure printed
    (ExitFailure n, _) -> fail (T.unpack (render producer) <> " exited with " <> show n)
    (_, ExitFailure n) -> fail (T.unpack (render consumer) <> " exited with " <> show n)

processOf :: Cmd -> CreateProcess
processOf command = proc (cmdProgram command) (cmdArgs command)
