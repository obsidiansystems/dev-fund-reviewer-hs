-- | The @dfreview eval@ command: the tools around the held-out eval, one
-- subcommand each. @pool@ prints the eligible issues of each stratum and
-- the sizes; @draw@ prints the draw for a seed and can write it to a file;
-- @guard@ reads the guarded folders; @sheet@ writes a grader's sheet;
-- @score@ scores a run; @gate@ holds a score to the baseline. Exit codes: 0
-- on a pass or nothing to do, 1 on a failure, 2 when the gate cannot compare.
module Dfreview.Eval.Cli (evalCommand) where

import Dfreview.Eval.Commands (runBlind, runDraw, runGate, runGuard, runPool, runReveal, runScore)
import Options.Applicative

-- | The @dfreview eval@ subcommands.
evalCommand :: Parser (IO ())
evalCommand =
  hsubparser
    ( mconcat
        [ command "pool" (info (pure runPool) (progDesc "Print the eligible issues of each stratum and the sizes"))
        , command "draw" (info drawCommand (progDesc "Print the draw for a seed or a merge time"))
        , command "guard" (info guardCommand (progDesc "Fail if a held-out issue appears in what the bot learns from"))
        , command "sheet" (info sheetCommand (progDesc "Write step 1 (blind) or step 2 (reveal) of a grader's sheet"))
        , command "score" (info scoreCommand (progDesc "Score a run folder against the grader's sheets"))
        , command "gate" (info gateCommand (progDesc "Hold a score to the baseline, and ask for a score where one is needed"))
        ]
    )

drawCommand :: Parser (IO ())
drawCommand =
  runDraw
    <$> optional (strOption (long "seed" <> metavar "HEX" <> help "The seed: the beacon round's randomness"))
    <*> optional (strOption (long "merged-at" <> metavar "TIME" <> help "Take the seed from the beacon round one day after this merge time"))
    <*> optional (strOption (long "out" <> metavar "FILE" <> help "Also write the draw here, in the form of eval/heldout.json"))

guardCommand :: Parser (IO ())
guardCommand =
  runGuard
    <$> optional (strOption (long "heldout" <> metavar "FILE" <> help "The draw; eval/heldout.json by default"))
    <*> optional (strArgument (metavar "ROOT" <> help "The bot repository; the root by default"))

sheetCommand :: Parser (IO ())
sheetCommand =
  hsubparser
    ( command "blind" (info blindP (progDesc "Write step 1: the criteria and delivery links, without the bot's verdicts"))
        <> command "reveal" (info revealP (progDesc "Write step 2: the bot's lines, from a complete step 1 whose sha256 a comment on GitHub holds; without --published, print that sha256"))
    )
  where
    blindP = runBlind <$> runOption <*> outOption "Where step 1 goes"
    revealP =
      runReveal
        <$> strOption (long "step1" <> metavar "FILE" <> help "The completed step 1")
        <*> optional
          ( (,,)
              <$> strOption (long "published" <> metavar "URL" <> help "The comment on GitHub that holds step 1's sha256; without it, the sha256 is printed")
              <*> runOption
              <*> outOption "Where step 2 goes"
          )

-- | @--run@: the run folder of one milestone.
runOption :: Parser FilePath
runOption = strOption (long "run" <> metavar "DIR" <> help "The run folder of one milestone")

-- | @--out@, with what goes there.
outOption :: String -> Parser FilePath
outOption what = strOption (long "out" <> metavar "FILE" <> help what)

scoreCommand :: Parser (IO ())
scoreCommand =
  runScore
    <$> strOption (long "runs" <> metavar "DIR" <> help "A folder with one run folder per issue")
    <*> strOption (long "sheets" <> metavar "DIR" <> help "A folder with one sheet folder per issue")
    <*> strOption (long "out" <> metavar "FILE" <> help "Where the summary goes, summary.json")

gateCommand :: Parser (IO ())
gateCommand =
  runGate
    <$> strOption (long "summary" <> metavar "FILE" <> help "The summary to hold to the baseline")
    <*> optional (strOption (long "baseline" <> metavar "FILE" <> help "eval/baseline.json by default"))
    <*> many (strOption (long "changed" <> metavar "FILE" <> help "A file of changed paths, one per line"))
