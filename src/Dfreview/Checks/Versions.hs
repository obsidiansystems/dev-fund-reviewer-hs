-- | MS-VERSION: the package versions the delivery report claims, and the
-- scoped npm versions the milestone promises. A version has to exist on its
-- registry and to have been published by the day of the report; a version
-- published later is a minor finding.
module Dfreview.Checks.Versions
  ( PackageVersion (..)
  , claimedPackages
  , listedPackages
  , neverPublished
  , promisedPackages
  , unclaimedPromises
  , linkedReleases
  , releaseLink
  , semver
  , promisedVerdict
  , registryVerdict
  , versionChecks
  , claimVerdict
  ) where

import Data.Char (isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime (..), diffDays)
import Dfreview.Checks.Input (CheckInput (..), reportText)
import Dfreview.Checks.Repos (sameRepo)
import Dfreview.Checks.Url (decodeSegment)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Markdown (Row (..), Table (..), codeSpans, tables)
import Dfreview.Regex (Regex, allCaptures, captures, matches, regex, regexI)
import Dfreview.Registry (Published (..), newestFirst, npmPage, versionHistory, versionPage)
import Dfreview.Text (day, plural)
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..), Status (..), reportNames)
import Dfreview.Types.Claim (Ecosystem (..), ecosystemName)
import Dfreview.Types.Milestone (Context (..), Criterion (..), Spec (..), Target (..), contextReportTime)
import Text.Read (readMaybe)

-- | One version of a package on its registry, as the report claims it or
-- the milestone promises it.
data PackageVersion = PackageVersion
  { packageEcosystem :: Ecosystem
  , packageName :: Text
  , packageVersion :: Text
  }
  deriving stock (Eq, Ord, Show)

-- | The package versions a text claims. A pair in backticks, such as
-- @`name\@1.2.3`@, is read as an npm package, since that is npm's own way
-- of writing one, and so is a scoped package in a table cell with a
-- version at the start of the next cell. An address on npm, crates.io or
-- PyPI is read when it carries a version, and an npm address also when a
-- version comes right after it. A crate address without a version takes
-- the one version written after the last crate address of its line, as
-- in "all `0.1.0`". A scoped package in backticks takes the one version
-- its paragraph writes right after npm ('npmVersion'), as in "Three
-- libraries are published to npm (0.4.0):", when all the scoped packages
-- in backticks there share one scope; a paragraph runs to the next blank
-- line, so it holds the list written right under such a sentence.
claimedPackages :: Text -> [PackageVersion]
claimedPackages text =
  nubOrd $
    linked Npm backtickClaim
      <> inTables
      <> listedPackages text
      <> linked Npm npmClaim
      <> concatMap lineCrates (T.lines text)
      <> linked Pypi pypiClaim
  where
    linked ecosystem pattern =
      [ written ecosystem name version
      | (name : versions) <- allCaptures pattern text
      , Just version <- [find (not . T.null) versions]
      ]
    inTables =
      [ written Npm name version
      | table <- tables text
      , cells <- map rowCells (tableRows table)
      , (name, next) <- zip cells (drop 1 cells)
      , matches scopedPackage name
      , Just (version : _) <- [captures cellVersion next]
      ]
    lineCrates line =
      [ written Crates name version
      | (name : own : _) <- allCaptures crateClaim line
      , let version = if T.null own then afterCrates line else own
      , not (T.null version)
      ]

-- | The scoped packages in backticks that take the one version their
-- paragraph writes right after npm, as 'claimedPackages' reads them.
listedPackages :: Text -> [PackageVersion]
listedPackages text = concatMap inParagraph (paragraphsOf text)
  where
    inParagraph paragraph = case (nubOrd versions, nubOrd scopes) of
      ([version], [_]) -> [written Npm name version | name <- names]
      _ -> []
      where
        versions = [found | (found : _) <- allCaptures npmVersion paragraph]
        names = filter (matches scopedPackage) (map snd (codeSpans paragraph))
        scopes = map (T.takeWhile (/= '/')) names

-- | The paragraphs of a text. A line of spaces ends one, as an empty line
-- does.
paragraphsOf :: Text -> [Text]
paragraphsOf = T.splitOn "\n\n" . T.unlines . map T.stripEnd . T.lines

-- | A version of a package, from its name and version as a text writes them.
written :: Ecosystem -> Text -> Text -> PackageVersion
written ecosystem name version = PackageVersion ecosystem (clean name) (clean version)

-- | A name, a version or a tag without the punctuation that may follow it
-- in a sentence.
clean :: Text -> Text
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

-- | A scoped npm package, as a table cell or a code span names it.
scopedPackage :: Regex
scopedPackage = regex "^@[A-Za-z0-9][\\w.-]*/[A-Za-z0-9][\\w.-]*$"

-- | The version a table cell starts with.
cellVersion :: Regex
cellVersion = regex "^[vV]?(\\d+\\.\\d+\\.\\d+[\\w.+-]*)"

-- | A version alone in a parenthesis right after npm, or npmjs.com, when a
-- word such as to or on stands before npm: "published to npm (0.4.0)".
-- Neither npm's own version, as in "npm 10.2.4", "npm: 10.2.4", "`npm`
-- 10.2.4" or "Node.js (20.11.1) and npm (10.2.4)", nor a version further
-- on, past other words, is the one the packages share. npm's own version
-- after such a word, as in "tested on npm (10.2.4)", is still taken for it.
npmVersion :: Regex
npmVersion = regexI "\\b(?:to|on|from|via|in|at)\\s+[*_]*(?:https?://)?(?:www\\.)?npm(?:js(?:\\.com)?)?[*_]*[ \\t]*\\([ \\t`*_]*v?(\\d+\\.\\d+\\.\\d+(?:-[\\w.-]*?\\w)?)[ \\t`*_]*\\)"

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

-- | The npm packages the milestone promises at a version: a scoped name
-- and a version right after it, in a criterion that names npm. A name with
-- no scope is left out, as a criterion's text has lost its backticks.
promisedPackages :: [Criterion] -> [PackageVersion]
promisedPackages criteria =
  nubOrd
    [ PackageVersion Npm name version
    | text <- map criterionText criteria
    , matches npmWord text
    , (name : version : _) <- allCaptures promisedPackage text
    ]

-- | A scoped npm package and the version right after it. A pre-release such
-- as 1.0.0-rc.1 is not read, since it is no promise of 1.0.0.
promisedPackage :: Regex
promisedPackage = regexI "(@[a-z0-9][\\w.-]*/[a-z0-9][\\w.-]*)(?:@|\\s+(?:version\\s+)?)v?(\\d+\\.\\d+(?:\\.\\d+)?)\\b(?![\\w.]*-\\w)"

-- | The word npm, or npmjs as in npmjs.com.
npmWord :: Regex
npmWord = regexI "\\bnpm(?:js)?\\b"

-- | A word for Rust's packages, also as in crates.io.
crateWord :: Regex
crateWord = regexI "\\b(?:crates?|cargo)\\b"

-- | The tag of each release of the given repositories that a text links, by
-- the release's page or one of its files.
linkedReleases :: [Text] -> Text -> [Text]
linkedReleases repos text = [decodeSegment (clean tag) | (repo : tag : _) <- allCaptures releaseLink text, any (sameRepo repo) repos]

-- | A release on GitHub: its repository and its tag, in which the address
-- may write a slash and an at sign as percent escapes.
releaseLink :: Regex
releaseLink = regexI "github\\.com/([\\w.-]+/[\\w.-]+)/releases/(?:tag|download)/([\\w.@%+-]+)"

-- | What follows the package's name in the tag of its release, as in
-- @\@acme\/sdk\@1.0.0@ or @\@acme\/sdk-v1.0.0@. In @\@acme\/sdk-react\@1.0.0@
-- the name goes on.
tagVersion :: Regex
tagVersion = regex "^[@/-]v?\\d"

-- | The check of a version the milestone promises, given the time of the
-- report, the release tags the report links on GitHub, and the registry's
-- record. As the checklist reads a promise, a release of the same major
-- version, at or after it and out by the day of the report, meets it; so
-- may a linked release on GitHub, which leaves the check unverified,
-- unless its tag names another scoped package.
promisedVerdict :: Rules -> UTCTime -> [Text] -> PackageVersion -> Either Text [Published] -> Check
promisedVerdict rules reportAt released package = \case
  Left why -> promised Unverified (registryUnread package why)
  Right published -> verdict published
  where
    name = packageName package
    version = packageVersion package
    named = "npm " <> name <> " " <> version
    promised status detail =
      (check rules "MS-VERSION" status ("promised " <> named) detail)
        { checkUrl = Just (npmPage name <> "?activeTab=versions")
        , checkPackage = Just name
        }
    unmet status rest = promised status ("The milestone promises " <> named <> rest)
    daysLate found = diffDays (utctDay (publishedAt found)) (utctDay reportAt)
    onTime found = daysLate found <= 0
    ofPackage tag = maybe (not ("@" `T.isPrefixOf` tag)) (matches tagVersion) (T.stripPrefix name tag)
    verdict published
      | (found : _) <- filter onTime meeting =
          promised Pass (publishedInTime name found <> ", as the milestone promises.")
      | any (meets version . T.takeWhileEnd isVersionChar) (filter ofPackage released) =
          unmet Unverified ", which npm did not have by the day of the delivery report; the report links a release on GitHub at that version."
      | (found : _) <- meeting =
          (unmet Fail (outLate found)){checkSeverity = Minor}
      | otherwise =
          (unmet Fail (", but no such version has been published; on the delivery date " <> latest <> ".")){checkCode = Just Absent}
      where
        meeting = sortOn publishedAt (filter (meets version . publishedVersion) published)
        outLate found =
          "; "
            <> publishedVersion found
            <> " was published "
            <> plural (fromInteger (daysLate found)) "day"
            <> " after the delivery report, when "
            <> maybe noVersion ("the latest version was " <>) newestAtReport
            <> "."
        newestAtReport = newest (filter onTime published)
        latest = case (newestAtReport, newest published) of
          (Just atReport, Just today) -> "the latest was " <> atReport <> ", and today it is " <> today
          (Nothing, Just today) -> noVersion <> ", and today the latest is " <> today
          (_, Nothing) -> noVersion
        noVersion = "npm had no version of it"
    newest = fmap publishedVersion . listToMaybe . newestFirst

-- | Whether a version meets a promised one: the same major version, and
-- the promised release or a later one in it, so that 2.0.3 and 2.1.0 meet
-- a promise of 2.0, and 2.0 one of 2.0.0. Neither a pre-release such as
-- 2.0.0-rc.1 nor a major version alone meets any.
meets :: Text -> Text -> Bool
meets promise version = case (numbers promise, numbers version) of
  (major : rest, major' : rest'@(_ : _)) ->
    major == major' && rest' <> repeat 0 >= rest && not ("-" `T.isInfixOf` version)
  _ -> False
  where
    numbers :: Text -> [Int]
    numbers = mapMaybe (readMaybe . T.unpack) . T.splitOn "." . T.takeWhile isVersionChar

-- | Whether a character can stand in the numbers of a version, as in 1.2.3.
isVersionChar :: Char -> Bool
isVersionChar c = isDigit c || c == '.'

-- | The promised versions that no version the report claims stands for. An
-- npm version of the same package that meets a promise stands for it.
unclaimedPromises :: [PackageVersion] -> [PackageVersion] -> [PackageVersion]
unclaimedPromises claimed promises = [promise | promise <- promises, not (any (standsFor promise) claimed)]
  where
    standsFor promise claim =
      packageEcosystem claim == Npm
        && packageName claim == packageName promise
        && meets (packageVersion promise) (packageVersion claim)

-- | One check per claimed version, at the day of the report, and one per
-- version the milestone promises that no claimed version stands for.
versionChecks :: CheckInput -> IO [Check]
versionChecks input = do
  claimedChecks <- mapM one claimed
  promisedChecks <- case reportedAt of
    Nothing -> pure []
    Just reportAt -> mapM (promise reportAt) (unclaimedPromises claimed (promisedPackages (specCriteria (contextSpec context))))
  pure (claimedChecks <> promisedChecks)
  where
    context = inputContext input
    reportedAt = contextReportTime context
    report = reportText context
    claimed = claimedPackages report
    released = linkedReleases (map targetRepo (contextTargets context)) report
    history package = versionHistory (inputHttp input) (packageEcosystem package) (packageName package)
    promise reportAt package = promisedVerdict (inputRules input) reportAt released package <$> history package
    one claim = registryVerdict input report claim <$> history claim

-- | What the registry's record of its package says of a version that the
-- report claims, given the report's text. A version that was never published
-- fails only where the report says which registry it means ('saysRegistry').
registryVerdict :: CheckInput -> Text -> PackageVersion -> Either Text [Published] -> Check
registryVerdict input report claim = \case
  Left why -> finding Unverified (registryUnread claim why)
  Right published -> decision (lookupVersion (packageVersion claim) published)
  where
    context = inputContext input
    finding = claimVerdict (inputRules input) claim
    decision Nothing
      | saysRegistry report claim =
          (finding Fail (neverPublished (listedPackages report) claim)){checkCode = Just Absent}
      | otherwise = finding Unverified registryNotSaid
    decision (Just found) =
      case day <$> contextReportTime context of
        Nothing ->
          finding Unverified "the day of the delivery report is not known, so whether the version was out by then is not known"
        Just dayOfReport
          | publishedOn <= dayOfReport ->
              finding Pass (publishedInTime (packageName claim) found <> ".")
          | otherwise ->
              (finding Fail (label claim <> " was published " <> publishedOn <> ", after the delivery report.")){checkSeverity = Minor}
      where
        publishedOn = day (publishedAt found)
    registryNotSaid =
      label claim <> " was never published, and this check could not tell whether the delivery report means npm or another registry."

-- | Whether a report says which registry it means for a version it claims.
-- An address or a scope says so. A name in backticks with no scope may be a
-- crate's, so the report has to link its page on npm, or to name npm, and no
-- crate, in a paragraph that claims it.
saysRegistry :: Text -> PackageVersion -> Bool
saysRegistry report claim@(PackageVersion ecosystem name _) =
  ecosystem /= Npm
    || "@" `T.isPrefixOf` name
    || name `elem` [clean linked | (linked : _) <- allCaptures npmClaim report]
    || any ofNpm (paragraphsOf report)
  where
    ofNpm paragraph =
      matches npmWord paragraph
        && not (matches crateWord paragraph)
        && claim `elem` claimedPackages paragraph

-- | The check of a version the report claims, which links the version's page
-- on its registry.
claimVerdict :: Rules -> PackageVersion -> Status -> Text -> Check
claimVerdict rules claim@(PackageVersion ecosystem name version) status detail =
  (check rules "MS-VERSION" status (label claim) detail)
    { checkUrl = Just (versionPage ecosystem name version)
    , checkPackage = Just name
    }

-- | The finding on a claimed version that was never published, given the
-- npm packages the report lists with one version ('listedPackages'): the
-- report gives that version for the packages it lists, or names the
-- package at it.
neverPublished :: [PackageVersion] -> PackageVersion -> Text
neverPublished listed claim
  | claim `elem` listed =
      "The delivery report gives " <> packageVersion claim <> " for the npm packages it lists, and " <> label claim <> " was never published."
  | otherwise =
      reportNames (label claim <> ", which was never published.")

lookupVersion :: Text -> [Published] -> Maybe Published
lookupVersion version published =
  case [entry | entry <- published, publishedVersion entry == version] of
    (entry : _) -> Just entry
    [] -> Nothing

-- | That a version of a package was out by the day of the report, as the
-- start of a sentence.
publishedInTime :: Text -> Published -> Text
publishedInTime name found =
  name <> " " <> publishedVersion found <> " was published " <> day (publishedAt found) <> ", by the day of the delivery report"

-- | Why the versions of a package are not known.
registryUnread :: PackageVersion -> Text -> Text
registryUnread package why =
  "the " <> ecosystemName (packageEcosystem package) <> " registry could not be read for " <> packageName package <> ": " <> why

-- | A version of a package as a finding names it, such as
-- @npm \@acme\/sdk\@1.0.0@.
label :: PackageVersion -> Text
label package = ecosystemLabel (packageEcosystem package) <> " " <> packageName package <> "@" <> packageVersion package

ecosystemLabel :: Ecosystem -> Text
ecosystemLabel = \case
  Npm -> "npm"
  Crates -> "crate"
  Pypi -> "PyPI package"
