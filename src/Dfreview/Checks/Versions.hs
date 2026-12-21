-- | MS-VERSION: the package versions the delivery report claims. A version
-- has to exist on its registry and to have been published by the day of the
-- report; a version published later is a minor finding.
module Dfreview.Checks.Versions (claimedPackages, versionChecks) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Config.Rules (check)
import Dfreview.Markdown (Row (..), Table (..), ownText, tables)
import Dfreview.Regex (Regex, allCaptures, captures, matches, regex)
import Dfreview.Registry (Published (..), versionHistory)
import Dfreview.Text (day)
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..), Status (..))
import Dfreview.Types.Claim (Ecosystem (..), ecosystemName)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), contextReportTime)

-- | The package versions a text claims. A pair in backticks, such as
-- @`name\@1.2.3`@, is read as an npm package, since that is npm's own way
-- of writing one, and so is a scoped package in a table cell with a
-- version at the start of the next cell. An address on npm, crates.io or
-- PyPI is read when it carries a version, and an npm address also when a
-- version comes right after it. A crate address without a version takes
-- the one version written after the last crate address of its line, as
-- in "all `0.1.0`".
claimedPackages :: Text -> [(Ecosystem, Text, Text)]
claimedPackages text =
  nubOrd (linked Npm backtickClaim <> inTables <> linked Npm npmClaim <> concatMap lineCrates (T.lines text) <> linked Pypi pypiClaim)
  where
    linked ecosystem pattern =
      [ (ecosystem, clean name, clean version)
      | (name : versions) <- allCaptures pattern text
      , Just version <- [find (not . T.null) versions]
      ]
    inTables =
      [ (Npm, clean name, clean version)
      | table <- tables text
      , row <- tableRows table
      , (name, next) <- zip (rowCells row) (drop 1 (rowCells row))
      , matches scopedPackage name
      , Just (version : _) <- [captures cellVersion next]
      ]
    lineCrates line =
      [ (Crates, clean name, clean version)
      | (name : own : _) <- allCaptures crateClaim line
      , let version = if T.null own then afterCrates line else own
      , not (T.null version)
      ]
    clean = T.dropWhileEnd (\c -> c `elem` (".;,:)" :: String))

-- | The version written after the last crate address of a line, when it is
-- the only one there; empty otherwise.
afterCrates :: Text -> Text
afterCrates line =
  case nubOrd [version | (rest : _) <- allCaptures crateTail line, (version : _) <- allCaptures semver rest] of
    [one] -> one
    _ -> ""

backtickClaim :: Regex
backtickClaim =
  regex
    "`(@?[A-Za-z0-9][\\w.-]*(?:/[A-Za-z0-9][\\w.-]*)?)@v?(\\d+\\.\\d+\\.\\d+[\\w.+-]*)`"

-- | A scoped npm package, as a table cell names it.
scopedPackage :: Regex
scopedPackage = regex "^@[A-Za-z0-9][\\w.-]*/[A-Za-z0-9][\\w.-]*$"

-- | The version a table cell starts with.
cellVersion :: Regex
cellVersion = regex "^[vV]?(\\d+\\.\\d+\\.\\d+[\\w.+-]*)"

-- | An npm address with the version in the address or right after it. A
-- version further on in the line, past other words, is not the package's.
npmClaim :: Regex
npmClaim =
  regex
    "https?://(?:www\\.)?npmjs\\.com/package/((?:@[\\w.-]+/)?[\\w.-]+)(?:/v/([\\w.-]+)|\\)?[ \\t`(]*[@v]?(\\d+\\.\\d+\\.\\d+[\\w.-]*))?"

crateClaim :: Regex
crateClaim =
  regex "https?://crates\\.io/crates/([\\w-]+)(?:/(\\d+\\.\\d+\\.\\d+[\\w.-]*))?"

-- | The rest of a line after its last crate address.
crateTail :: Regex
crateTail = regex "https?://crates\\.io/crates/[\\w-]+(?:/\\d+\\.\\d+\\.\\d+[\\w.-]*)?(?!.*https?://crates\\.io/crates/)(.*)"

-- | A version: 1.2.3, v1.2.3 or 1.2.3-rc.1.
semver :: Regex
semver = regex "\\bv?(\\d+\\.\\d+\\.\\d+(?:-[\\w.]+)?)\\b"

pypiClaim :: Regex
pypiClaim =
  regex "https?://pypi\\.org/project/([\\w.-]+)(?:/(\\d+(?:\\.\\d+)+[\\w.-]*))?"

-- | One check per claimed version, at the day of the report.
versionChecks :: CheckInput -> IO [Check]
versionChecks input = mapM one (claimedPackages (reportText (inputContext input)))
  where
    reportDay = day <$> contextReportTime (inputContext input)
    one (ecosystem, name, version) = do
      answer <- versionHistory (inputHttp input) ecosystem name
      pure $ case answer of
        Left why -> unread ecosystem name version why
        Right published -> decision ecosystem name version (lookupVersion version published)
    decision ecosystem name version Nothing =
      ( check
          (inputRules input)
          "MS-VERSION"
          Fail
          (label ecosystem name version)
          ("The delivery report names " <> label ecosystem name version <> ", which was never published.")
      )
        { checkCode = Just Absent
        , checkUrl = Just (registryUrl ecosystem name version)
        }
    decision ecosystem name version (Just found) =
      case reportDay of
        Nothing ->
          ( check
              (inputRules input)
              "MS-VERSION"
              Unverified
              (label ecosystem name version)
              "the day of the delivery report is not known, so whether the version was out by then is not known"
          )
            { checkUrl = Just (registryUrl ecosystem name version)
            }
        Just dayOfReport
          | day (publishedAt found) <= dayOfReport ->
              ( check
                  (inputRules input)
                  "MS-VERSION"
                  Pass
                  (label ecosystem name version)
                  (name <> " " <> version <> " was published " <> day (publishedAt found) <> ", by the day of the delivery report.")
              )
                { checkUrl = Just (registryUrl ecosystem name version)
                }
          | otherwise ->
              ( check
                  (inputRules input)
                  "MS-VERSION"
                  Fail
                  (label ecosystem name version)
                  (label ecosystem name version <> " was published " <> day (publishedAt found) <> ", after the delivery report.")
              )
                { checkSeverity = Minor
                , checkUrl = Just (registryUrl ecosystem name version)
                }
    unread ecosystem name version why =
      ( check
          (inputRules input)
          "MS-VERSION"
          Unverified
          (label ecosystem name version)
          ("the " <> ecosystemName ecosystem <> " registry could not be read for " <> name <> ": " <> why)
      )
        { checkUrl = Just (registryUrl ecosystem name version)
        }

lookupVersion :: Text -> [Published] -> Maybe Published
lookupVersion version published =
  case [entry | entry <- published, publishedVersion entry == version] of
    (entry : _) -> Just entry
    [] -> Nothing

label :: Ecosystem -> Text -> Text -> Text
label ecosystem name version = ecosystemLabel ecosystem <> " " <> name <> "@" <> version

ecosystemLabel :: Ecosystem -> Text
ecosystemLabel = \case
  Npm -> "npm"
  Crates -> "crate"
  Pypi -> "PyPI package"

registryUrl :: Ecosystem -> Text -> Text -> Text
registryUrl ecosystem name version = case ecosystem of
  Npm -> "https://www.npmjs.com/package/" <> name <> "/v/" <> version
  Crates -> "https://crates.io/crates/" <> name <> "/" <> version
  Pypi -> "https://pypi.org/project/" <> name <> "/" <> version

-- | The delivery report as the checks read it: the comments' own text.
reportText :: Context -> Text
reportText context = T.intercalate "\n\n" [ownText (reportBody comment) | comment <- contextDelivery context]
