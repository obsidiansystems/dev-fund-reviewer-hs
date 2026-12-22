-- | Claims whose source is a record rather than a text: a package version on
-- a registry, a release or tag on GitHub, and a value in a Scan answer.
module Dfreview.Verify.Claims.Facts
  ( verifyPackage
  , verifyRelease
  , verifyScanFact
  ) where

import Data.List (find)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Registry (Published (..))
import Dfreview.Text (day)
import Dfreview.Types.Claim (ClaimInput (..), Ecosystem (..), Standing (..), Trust (..), VerifiedClaim)
import Dfreview.Types.Milestone (Target (..), contextReportTime)
import Dfreview.Verify.Claims.Common
import Dfreview.Verify.Sources (Facts (..), Release (..), Sources (..))

-- | A version of a package, and whether it was published by the day of the
-- report.
verifyPackage :: Sources -> Facts -> ClaimInput -> Ecosystem -> Text -> Text -> IO (Either Text VerifiedClaim)
verifyPackage sources facts input ecosystem name version = do
  history <- sourceVersions sources ecosystem name
  pure $ case history of
    Left why -> Left ("the " <> ecosystemWord ecosystem <> " registry could not be read: " <> why)
    Right versions -> case find (matchesVersion version) versions of
      Nothing -> Left (name <> " " <> version <> " is not on the " <> ecosystemWord ecosystem <> " registry")
      Just published ->
        let report = contextReportTime (factsContext facts)
            publishedDay = day (publishedAt published)
            standing = case report of
              Nothing -> Stated
              Just reported
                | publishedDay > day reported -> Failed
                | otherwise -> Observed
            reportWords = maybe "no report time is known" (\reported -> "the report is dated " <> day reported) report
         in Right
              ( verified
                  input
                  Independent
                  standing
                  (name <> " " <> publishedVersion published <> " was published on " <> publishedDay <> "; " <> reportWords)
                  (Just publishedDay)
                  [registryUrl ecosystem name (publishedVersion published)]
              )

matchesVersion :: Text -> Published -> Bool
matchesVersion wanted published = publishedVersion published == wanted || publishedVersion published == stripV wanted
  where
    stripV value = fromMaybe value (T.stripPrefix "v" value)

ecosystemWord :: Ecosystem -> Text
ecosystemWord = \case
  Npm -> "npm"
  Crates -> "crates.io"
  Pypi -> "PyPI"

registryUrl :: Ecosystem -> Text -> Text -> Text
registryUrl ecosystem name version = case ecosystem of
  Npm -> "https://www.npmjs.com/package/" <> name <> "/v/" <> version
  Crates -> "https://crates.io/crates/" <> name <> "/" <> version
  Pypi -> "https://pypi.org/project/" <> name <> "/" <> version <> "/"

-- | A release or a tag of a delivered repository, and whether the report
-- came after it. A tag with no release is 'Stated': GitHub's list of tags
-- gives no time, so nothing read here shows it was there when the report
-- was posted.
verifyRelease :: Sources -> Facts -> ClaimInput -> Text -> Text -> Bool -> IO (Either Text VerifiedClaim)
verifyRelease sources facts input repo tag present = case targetOf facts repo of
  Nothing -> pure (Left (repo <> " is not a delivered repository in this review"))
  Just _
    | not present, Left why <- chosenWords tag -> pure (Left why)
  Just target -> do
    answer <- sourceReleases sources (targetRepo target)
    pure $ case answer of
      Left why -> Left ("the releases and tags of " <> targetRepo target <> " could not be read: " <> why)
      Right releases ->
        let matching = filter ((== tag) . releaseTag) releases
            exists = not (null matching)
            whole = targetRepo target <> "@" <> T.take 12 (targetSha target)
            report = contextReportTime (factsContext facts)
         in if present /= exists
              then
                Left
                  ( if present
                      then "GitHub lists no release and no tag named " <> tag <> " of " <> whole
                      else "GitHub lists a release or a tag named " <> tag <> " of " <> whole <> ": cite it with present true"
                  )
              else
                let late = any (\release -> releaseIsRelease release && maybe False (\at -> maybe False (\reported -> day at > day reported) report) (releaseAt release)) matching
                    standing
                      | late = Failed
                      | present && null published = Stated
                      | otherwise = Observed
                    published = mapMaybe (fmap day . releaseAt) (filter releaseIsRelease matching)
                    summary =
                      tag
                        <> (if present then " is a release or a tag of " else " is not a release or a tag of ")
                        <> whole
                        <> case published of
                          [] -> ""
                          days -> ", published " <> T.intercalate ", " days
                 in Right
                      ( verified
                          input
                          Independent
                          standing
                          summary
                          (case published of [] -> Nothing; first : _ -> Just first)
                          [ if present
                              then "https://github.com/" <> targetRepo target <> "/releases/tag/" <> tag
                              else "https://github.com/" <> targetRepo target <> "/releases"
                          ]
                      )

-- | A value in a Scan answer: a string, number or boolean at a JSON
-- pointer.
verifyScanFact :: Sources -> Facts -> ClaimInput -> Text -> Text -> IO (Either Text VerifiedClaim)
verifyScanFact sources _ input path pointer = do
  answer <- sourceScan sources path
  pure $ case answer of
    Left why -> Left why
    Right value -> case jsonPointer pointer value >>= scalarText of
      Nothing -> Left (pointer <> " is not a single string, number or boolean in the Scan answer")
      Just found ->
        Right
          ( verified
              input
              Independent
              Observed
              ("Scan GET " <> path <> ": " <> pointer <> " is " <> found)
              (Just (T.take 1500 found))
              ["Scan GET " <> path]
          )
