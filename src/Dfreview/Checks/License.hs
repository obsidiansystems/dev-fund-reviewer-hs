-- | MS-LICENSE: the license file at the root of each delivered commit, the
-- license that GitHub reads in it, and whether the delivery report names
-- another one.
module Dfreview.Checks.License (licenseChecks, namedLicenses) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), deliveredTrees, fileUrl, reportText)
import Dfreview.Checks.Paths (licenseFiles)
import Dfreview.Config.Rules (check)
import Dfreview.GitHub (ghGet, logUnread)
import Dfreview.Regex (Regex, matches, regex, regexI)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Check (Check (..), Status (..), reportNames)
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Verify.Claims.Common (treeUrl)

-- | GitHub's answer on a repository's license, by its SPDX name. A file
-- that GitHub knows no license for has the name @NOASSERTION@.
newtype LicenseAnswer = LicenseAnswer Text

instance FromJSON LicenseAnswer where
  parseJSON = withObject "license answer" $ \object -> do
    license <- object .: "license"
    LicenseAnswer <$> license .: "spdx_id"

-- | The check of each delivered repository's license. It fails where the
-- commit has no license file. Where the report names licenses and not the
-- one that GitHub reads in the file, it leaves that to a person, as the
-- report may name the license of a tool or of another repository.
licenseChecks :: CheckInput -> IO [Check]
licenseChecks input = mapM (oneTarget input) (deliveredTrees input)

-- | The check of one delivered repository, from the files of its commit.
oneTarget :: CheckInput -> (Target, Maybe [FilePath]) -> IO Check
oneTarget input (target, held) = case licenseFiles <$> held of
  Nothing -> pure (verdict Unverified ("The delivered code of " <> commit <> " could not be read."))
  Just [] ->
    pure
      (verdict Fail (repo <> " has no license file at the delivered commit " <> short <> "."))
        { checkUrl = Just (treeUrl repo (targetSha target))
        }
  Just (file : others) -> do
    -- of a repository with a file for each of two licenses GitHub names one alone
    found <- if null others then readByGitHub else pure Nothing
    pure (ofFile (T.pack file) found){checkUrl = Just (fileUrl target file Nothing)}
  where
    readByGitHub =
      ghGet (inputGitHub input) ("repos/" <> repo <> "/license?ref=" <> targetSha target) >>= \case
        Right (LicenseAnswer name) | name `elem` map fst knownLicenses -> pure (Just name)
        Right _ -> pure Nothing
        Left err -> Nothing <$ logUnread ("the license of " <> commit) "the review does not say which one it is" err
    repo = targetRepo target
    short = T.take 12 (targetSha target)
    commit = repo <> " at " <> short
    verdict status = check (inputRules input) "MS-LICENSE" status repo
    named = namedLicenses (reportText (inputContext input))
    ofFile file (Just license)
      | null named || license `elem` named = verdict Pass (file <> " is in " <> commit <> ", and GitHub reads it as " <> license <> ".")
      | otherwise = verdict Unverified (reportNames (sentenceList named <> ", " <> readAs license))
    ofFile file Nothing = verdict Pass (file <> " is in " <> commit <> ".")
    readAs license = "and GitHub reads the license of " <> commit <> " as " <> license <> "; the report may name the license of another work."

-- | The licenses that a text names, by their SPDX names.
namedLicenses :: Text -> [Text]
namedLicenses text = [name | (name, pattern) <- knownLicenses, matches pattern text]

-- | The licenses that the check can tell apart, by their SPDX names, each
-- with the ways to write it. A bare BSD can be either of the two.
knownLicenses :: [(Text, Regex)]
knownLicenses =
  [ ("Apache-2.0", regexI "\\bapache(?: software)?(?:[ -]licen[cs]e|[ ,v-]*2(?!\\.[1-9]))")
  , ("MIT", regex "\\bMIT\\b")
  , ("BSD-2-Clause", regex "\\bBSD\\b(?![ -]?3)")
  , ("BSD-3-Clause", regex "\\bBSD\\b(?![ -]?2)")
  , ("MPL-2.0", regex "\\bMPL\\b|\\bMozilla Public License\\b")
  , ("GPL-3.0", regex "\\bGPL(?![ v-]*2)")
  , ("AGPL-3.0", regex "\\bAGPL")
  ]
