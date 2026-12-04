-- | @dfreview-host@: the test host's service, which runs a review's plan
-- and signs its result, and the tool that makes the Ed25519 key it signs
-- with.
module Main (main) where

import Control.Monad (join)
import Data.Text qualified as T
import Dfreview.Host.Config (keyEntry, newSecretKey, publicBytes, readHostConfig, readKeyFile, writeSecretKey)
import Dfreview.Host.Server (startHost)
import Options.Applicative
import System.Directory (doesFileExist)

main :: IO ()
main = join (customExecParser (prefs showHelpOnEmpty) (info (commands <**> helper) description))
  where
    description = progDesc "The test host of the Milestone Review Bot"

-- | The service when no subcommand is given, or a key file to write or read.
data Command = Serve | Keygen FilePath

commands :: Parser (IO ())
commands = run <$> (maybe Serve Keygen <$> optional (hsubparser (command "keygen" (info keygenDescription (progDesc "Make a signing key and print its entry for config/test-host.json")))))
  where
    keygenDescription = strArgument (metavar "FILE" <> help "Where the secret key is, or will be")

run :: Command -> IO ()
run = \case
  Serve -> readHostConfig >>= startHost
  Keygen path -> keygen path

-- | A new key file, and the entry that publishes its public half; or, when
-- the file is there already, the entry of the key in it.
keygen :: FilePath -> IO ()
keygen path = do
  there <- doesFileExist path
  bytes <-
    if there
      then readKeyFile path
      else do
        fresh <- newSecretKey
        writeSecretKey path fresh
        pure fresh
  public <- either (fail . T.unpack) pure (publicBytes bytes)
  putStrLn (T.unpack (keyEntry public))
