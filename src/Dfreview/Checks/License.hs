-- | MS-LICENSE: the license files at the root of each delivered commit,
-- where there is one alone the license that GitHub reads in it, and whether
-- the delivery report names another license.
module Dfreview.Checks.License (licenseChecks, namedLicenses) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), deliveredTrees, fileUrl, reportText)
import Dfreview.Checks.Paths (licenseFiles)
import Dfreview.Config.Rules (check)
import Dfreview.GitHub (GhError (..), ghGet, logUnread)
import Dfreview.Regex (Regex, matches, regex, regexI)
import Dfreview.Text (isAre, mentioned, sentenceList)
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

-- | What the review knows of the license of a commit that has a license file.
data LicenseRead
  = -- | GitHub reads the one license file as this license, by its SPDX name.
    ReadAs Text
  | -- | GitHub names no license for the one license file.
    NotNamed
  | -- | GitHub's answer could not be read.
    NotRead
  | -- | The commit has several license files, so GitHub was not asked.
    NotAsked

-- | The check of each delivered repository's license. It fails where the
-- commit has no license file. Where the report names licenses and not the
-- one that GitHub reads in the file, it leaves that to a person, as the
-- report may name the license of a tool or of another repository. It passes
-- a license that it does not look for in the report ('knownLicenses'), since
-- it cannot tell whether the report names it. Where the check names no
-- license, it says why.
licenseChecks :: CheckInput -> IO [Check]
licenseChecks input = mapM (oneTarget input) (deliveredTrees input)

-- | The check of one delivered repository, from the files of its commit.
oneTarget :: CheckInput -> (Target, Maybe [FilePath]) -> IO Check
oneTarget input (target, held) = case licenseFiles <$> held of
  Nothing -> pure (verdict Unverified ("The delivered code of " <> commit <> " could not be read."))
  Just [] ->
    pure
      (verdict Fail (repo <> " has no license file at the delivered commit " <> short <> "."))
        { checkUrl = Just (treeUrl repo sha)
        }
  Just files@(file : others) -> do
    -- of a repository with a file for each of two licenses GitHub names one alone
    found <- if null others then readByGitHub else pure NotAsked
    let start = mentioned (map T.pack files) <> " " <> isAre (length files) <> " in " <> commit
    pure (ofFiles start found){checkUrl = Just (fileUrl target file Nothing)}
  where
    readByGitHub =
      ghGet (inputGitHub input) ("repos/" <> repo <> "/license?ref=" <> sha) >>= \case
        Right (LicenseAnswer "NOASSERTION") -> pure NotNamed
        Right (LicenseAnswer name) -> pure (ReadAs name)
        Left GhNotFound -> pure NotNamed
        Left err -> NotRead <$ logUnread ("the license of " <> commit) "the review does not say which one it is" err
    repo = targetRepo target
    sha = targetSha target
    short = T.take 12 sha
    commit = repo <> " at " <> short
    verdict status = check (inputRules input) "MS-LICENSE" status repo
    named = namedLicenses (reportText (inputContext input))
    ofFiles start = \case
      ReadAs license
        | null named || license `elem` named || license `notElem` map fst knownLicenses ->
            verdict Pass (start <> ", and GitHub reads it as " <> license <> ".")
        | otherwise -> verdict Unverified (reportNames (sentenceList named <> ", " <> readAs license))
      NotNamed -> verdict Pass (start <> ", and GitHub names no license for it.")
      NotRead -> verdict Pass (start <> "; the review could not read from GitHub which license it is.")
      NotAsked -> verdict Pass (start <> "; the review did not ask GitHub which licenses they are.")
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
