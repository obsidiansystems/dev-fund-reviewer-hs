-- | MS-VERSION: the package versions the delivery report claims. A version
-- has to exist on its registry and to have been published by the day of the
-- report; a version published later is a minor finding.
module Dfreview.Checks.Versions (claimedPackages, versionChecks) where

import Data.List (nub)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Config (check)
import Dfreview.Markdown (ownText)
import Dfreview.Registry (Published (..), versionHistory)
import Dfreview.Regex (Regex, allCaptures, regex)
import Dfreview.Text (day)
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..), Status (..))
import Dfreview.Types.Claim (Ecosystem (..), ecosystemName)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), contextReportTime)

-- | The package versions a text claims: backticked @name\@1.2.3@ pairs, and
-- npm and crates.io addresses that carry a version.
claimedPackages :: Text -> [(Ecosystem, Text, Text)]
claimedPackages text = nub (backticked <> npmLinks <> crateLinks)
  where
    backticked = [(ecosystemOf name, clean name, clean version) | (name : version : _) <- allCaptures backtickClaim text]
    npmLinks =
      [ (Npm, clean name, clean version)
      | (name : version : _) <- allCaptures npmClaim text
      , not (T.null version)
      ]
    crateLinks =
      [ (Crates, clean name, clean version)
      | (name : version : _) <- allCaptures crateClaim text
      , not (T.null version)
      ]
    clean = T.dropWhileEnd (\c -> c `elem` (".;,:)" :: String))

ecosystemOf :: Text -> Ecosystem
ecosystemOf _ = Npm

backtickClaim :: Regex
backtickClaim =
  regex
    "`(@?[A-Za-z0-9][\\w.-]*(?:/[A-Za-z0-9][\\w.-]*)?)@v?(\\d+\\.\\d+\\.\\d+[\\w.+-]*)`"

npmClaim :: Regex
npmClaim =
  regex
    "https?://(?:www\\.)?npmjs\\.com/package/((?:@[\\w.-]+/)?[\\w.-]+)(?:/v/([\\w.-]+))?"

crateClaim :: Regex
crateClaim =
  regex "https?://crates\\.io/crates/([\\w-]+)(?:/(\\d+\\.\\d+\\.\\d+[\\w.-]*))?"

-- | One check per claimed version, at the day of the report.
versionChecks :: CheckInput -> IO [Check]
versionChecks input = do
  checks <- mapM one (claimedPackages (reportText (inputContext input)))
  pure checks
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
