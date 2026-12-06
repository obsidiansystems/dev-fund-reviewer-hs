-- | The lines of the host check about the @dfreview-host@ service: its
-- systemd unit, its settings and its signing key.
--
-- The service is set up separately from the rest of the host. Until its
-- unit is installed, these lines inform and do not make the host unfit.
module Dfreview.Host.Admin.Check.Service
  ( serviceRows
  , keyText
  ) where

import Control.Exception (SomeException, try)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Config (HostKey (..), Root, loadHostKeys, rootFile)
import Dfreview.Host.Admin.Check.Rows (Row, need, note)
import Dfreview.Host.Admin.EnvFile (hostSettingsFile, readSetting, setting)
import Dfreview.Host.Config (keyIdOf, publicBytes, readKeyFile)
import Dfreview.Process (Finished (..), cmd, run)
import System.Directory (doesFileExist, doesPathExist)

-- | Where the example of the service's settings is, in the bot's files.
exampleFile :: Root -> FilePath
exampleFile root = rootFile root "sandbox/host/dfreview-host.env.example"

-- | Whether the host service is installed, enabled and running.
serviceRows :: Root -> IO [Row]
serviceRows root = do
  enabled <- T.strip . finishedOut <$> run (cmd "systemctl" ["is-enabled", "dfreview-host.service"])
  active <- T.strip . finishedOut <$> run (cmd "systemctl" ["is-active", "dfreview-host.service"])
  -- an older systemd prints nothing for a unit it has no file of, a newer
  -- one prints not-found
  let installed = enabled `notElem` ["", "not-found"]
      row name text ok = if installed then need name text ok else note name text
      unit =
        if installed
          then need "unit dfreview-host.service" (enabled <> ", " <> (if T.null active then "inactive" else active)) (enabled == "enabled" && active == "active")
          else note "unit dfreview-host.service" "not installed (dfreview-host setup service); without it this host accepts no plans"
  settings <- settingsRow root row
  key <- keyRow root row
  pure [unit, settings, key]

-- | The settings file must exist, and its audience must no longer be the
-- placeholder of the example file.
settingsRow :: Root -> (Text -> Text -> Bool -> Row) -> IO Row
settingsRow root row = do
  present <- doesFileExist hostSettingsFile
  if not present
    then pure (row "service settings" ("no " <> file <> " (dfreview-host setup service installs it from the example)") False)
    else do
      audience <- readSetting hostSettingsFile "DFREVIEW_HOST_AUDIENCE"
      example <- try (TIO.readFile (exampleFile root))
      let placeholder = either (\(_ :: SomeException) -> Nothing) (setting "DFREVIEW_HOST_AUDIENCE") example
          stillExample = isJust audience && audience == placeholder
      pure . row "service settings" (file <> (if stillExample then ": DFREVIEW_HOST_AUDIENCE is still the example's value, not the Fund's" else "")) $
        not stillExample
  where
    file = T.pack hostSettingsFile

-- | The signing key must be readable by root alone, and this installation
-- of the bot must list its public half, or reviews ignore what the host
-- signs.
keyRow :: Root -> (Text -> Text -> Bool -> Row) -> IO Row
keyRow root row = do
  named <- readSetting hostSettingsFile "DFREVIEW_HOST_KEY_FILE"
  case named of
    Nothing -> pure (row "host key" (T.pack hostSettingsFile <> " does not set DFREVIEW_HOST_KEY_FILE") False)
    Just path -> do
      present <- doesPathExist (T.unpack path)
      if not present
        then pure (row "host key" ("no " <> path <> " (dfreview-host setup service makes it)") False)
        else do
          loaded <- try (readKeyFile (T.unpack path))
          listed <- map hostKeyId <$> loadHostKeys root
          pure . uncurry (row "host key") $ case loaded of
            Left (problem :: SomeException) -> (path <> " cannot be used: " <> T.pack (show problem), False)
            Right bytes -> keyText path listed (keyIdOf <$> publicBytes bytes)

-- | What the check says about a key file, given the ids this installation
-- lists and the id of the key in the file.
keyText :: Text -> [Text] -> Either Text Text -> (Text, Bool)
keyText path listed = \case
  Left problem -> (path <> ": " <> problem, False)
  Right keyId
    | keyId `elem` listed -> (path <> ": the key " <> keyId <> ", which config/test-host.json lists", True)
    | otherwise ->
        ( path <> ": the key " <> keyId <> ", which config/test-host.json does not list, so reviews use no result this host signs"
        , False
        )
