-- | The settings files of the test host under @\/etc\/dfreview\/@. They are
-- in the form systemd reads as an @EnvironmentFile@: one @NAME=value@ on a
-- line, with @#@ starting a comment.
module Dfreview.Host.Admin.EnvFile
  ( settingsDir
  , makeSettingsDir
  , hostSettingsFile
  , egressSettingsFile
  , setting
  , withSetting
  , readSetting
  ) where

import Control.Exception (IOException, try)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import System.Directory (createDirectory, doesDirectoryExist)
import System.FilePath ((</>))
import System.Posix.Files (setFileMode)

-- | The folder of the test host's settings. Only root may open it.
settingsDir :: FilePath
settingsDir = "/etc/dfreview"

-- | The settings of the @dfreview-host@ service.
hostSettingsFile :: FilePath
hostSettingsFile = settingsDir </> "host.env"

-- | The host's choice about the firewall's INPUT chain.
egressSettingsFile :: FilePath
egressSettingsFile = settingsDir </> "egress.env"

-- | The value a file's text gives a name: that of the last line which sets
-- it, without the white space and the quotes around it. 'Nothing' when no
-- line sets the name.
setting :: Text -> Text -> Maybe Text
setting name = listToMaybe . reverse . mapMaybe valueOf . T.lines
  where
    valueOf line = case T.breakOn "=" (T.stripStart line) of
      (key, rest)
        | T.strip key == name, Just value <- T.stripPrefix "=" rest -> Just (unquote (T.strip value))
      _ -> Nothing
    unquote value = case T.uncons value of
      Just (quote, _)
        | quote `elem` ['"', '\'']
        , T.length value >= 2
        , T.takeEnd 1 value == T.singleton quote ->
            T.dropEnd 1 (T.drop 1 value)
      _ -> value

-- | Create the settings folder, for root alone, unless it is there.
makeSettingsDir :: IO ()
makeSettingsDir = do
  present <- doesDirectoryExist settingsDir
  if present
    then pure ()
    else do
      createDirectory settingsDir
      setFileMode settingsDir 0o700

-- | The file's text with one name set to a value: every earlier line that
-- set the name is dropped, and one new line is added at the end.
withSetting :: Text -> Text -> Text -> Text
withSetting name value text =
  T.unlines (filter (not . sets) (T.lines text) <> [name <> "=" <> value])
  where
    sets line = T.strip (fst (T.breakOn "=" line)) == name && T.isInfixOf "=" line

-- | A setting of a file on disk; 'Nothing' when the file cannot be read or
-- does not set the name.
readSetting :: FilePath -> Text -> IO (Maybe Text)
readSetting path name = do
  text <- try (TIO.readFile path)
  pure $ case text of
    Left (_ :: IOException) -> Nothing
    Right contents -> setting name contents
