-- | The planner for Daml projects: @dpm build@ and @dpm test@ with the SDK
-- the project pins.
--
-- The run image has one or more Daml SDKs built in, under
-- @\/opt\/dpm\/\<version\>@. A project that pins another 3.x version gets it
-- installed by @dpm install@ in phase 1. A project that pins an SDK 2.x is
-- not run: that needs the older @daml@ assistant, which the image does not
-- have.
module Dfreview.Sandbox.Plan.Daml
  ( damlPlan
  , damlPackages
  , damlSdk
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isAlphaNum, isAscii, isDigit)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Yaml qualified as Yaml
import Dfreview.Regex (captures, regex)
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)
import Dfreview.Sandbox.Shell (shellQuote)
import Text.Read (readMaybe)

-- | The SDK version that @daml.yaml@ or @multi-package.yaml@ pins. It is
-- read as text, so that a version such as @3.10@ is not read as a number.
damlSdk :: ProjectFiles -> Maybe Text
damlSdk files = do
  text <- filesOf "daml.yaml" files <> filesOf "multi-package.yaml" files
  [version] <- captures (regex "(?m)^[ \\t]*sdk-version:[ \\t]*[\"']?([^\\s\"'#]+)") text
  pure version

-- | The package folders that a @multi-package.yaml@ lists under
-- @packages@. 'Nothing' when the file has no such list, or when one of the
-- folders is not a plain path inside the repository.
damlPackages :: Text -> Maybe [Text]
damlPackages yaml = case Yaml.decodeEither' (TE.encodeUtf8 yaml) of
  Right (Object top) | Just (Array items) <- KeyMap.lookup "packages" top -> traverse folder (toList items)
  _ -> Nothing
  where
    folder = \case
      String path | insideRepository path -> Just path
      _ -> Nothing
    insideRepository path =
      not (T.null path)
        && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("./_-" :: String))) path
        && not (T.isPrefixOf "/" path)
        && not (T.isInfixOf ".." path)

-- | The plan for a Daml project, given the SDK versions built into the run
-- image.
--
-- A project with a @multi-package.yaml@ builds all its packages together
-- and then runs each package's tests in its own folder, so that one
-- package's failure does not hide the others' results.
damlPlan :: [Text] -> ProjectFiles -> LangPlan
damlPlan imageSdks files = case (damlSdk files, newest imageSdks) of
  (Just pinned, _)
    | T.isPrefixOf "2." pinned ->
        emptyPlan {langSkip = Just ("the project pins Daml SDK " <> pinned <> ", and the test environment runs SDK 3 only")}
    | not (plainVersion pinned) ->
        emptyPlan {langSkip = Just "the project pins a Daml SDK version that the review could not read"}
  (_, Nothing) -> emptyPlan {langSkip = Just "the test environment's image has no Daml SDK"}
  (pinned, Just imageSdk) ->
    let installed = [sdk | Just sdk <- [pinned], sdk `notElem` imageSdks]
        home = case pinned of
          Just sdk | sdk `elem` imageSdks -> "/opt/dpm/" <> sdk
          Just _ -> "/w/dpm"
          Nothing -> "/opt/dpm/" <> imageSdk
     in emptyPlan
          { langEnv = [("DPM_HOME", home), ("PATH", "/opt/dpm/" <> imageSdk <> "/bin:$PATH")]
          , langSources = ["daml" | not (null installed)]
          , langFetch = ["dpm install " <> sdk | sdk <- installed]
          , langTest = ownCommands
          , langCommand = "dpm test"
          }
  where
    plainVersion version = T.all (\c -> isAscii c && (isAlphaNum c || c `elem` (".-" :: String))) version
    ownCommands = case filesOf "multi-package.yaml" files >>= damlPackages of
      Just packages@(_ : _) ->
        ["dpm build --all", "dfr_failed=0"]
          <> ["{ echo '[dfreview] dpm test in " <> package <> "'; (cd " <> shellQuote package <> " && dpm test) || dfr_failed=1; }" | package <- packages]
          <> ["[ \"$dfr_failed\" = 0 ]"]
      _ -> ["dpm build", "dpm test"]

-- | The newest of a list of versions, comparing their numbers.
newest :: [Text] -> Maybe Text
newest = listToMaybe . reverse . sortOn numbers
  where
    numbers :: Text -> [Int]
    numbers = mapMaybe (readMaybe . T.unpack . T.takeWhile isDigit) . T.splitOn "."
