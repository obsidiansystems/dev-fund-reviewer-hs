-- | The Daml packages of a repository, as the build files that the review read
-- describe them: the folders that hold them, the DARs that they take and the
-- packages that build those, and why some of them cannot be built.
module Dfreview.Sandbox.Plan.DamlPackages
  ( withoutPin
  , packageFiles
  , damlPackages
  , packageFolders
  , packagesRead
  , onlyPackages
  , neededPackages
  , darBuilds
  , unbuildable
  , fetchWords
  , remoteWords
  , sourceNotHeld
  , remoteDars
  , resolve
  ) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Aeson (Object, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (fold, toList)
import Data.List (find, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Yaml qualified as Yaml
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.Sandbox.Plan.DamlNeeded (DarBuild (..))
import Dfreview.Sandbox.Project (ProjectFiles (..), damlInRoot, filesOf, hasFile, holds, insideRepository, neededCap, packageCap)
import System.FilePath (joinPath, normalise, splitDirectories, takeDirectory, takeFileName, (</>))

-- | The files of a repository without the @daml.yaml@ of its root when that
-- one only pins the SDK. It is no package, and @dpm@ ignores it, so the
-- packages are looked for in the folders. Beside a @multi-package.yaml@ it
-- stays, as the root holds a project then.
withoutPin :: ProjectFiles -> ProjectFiles
withoutPin files
  | not (hasFile "multi-package.yaml" files)
  , Just ["sdk-version"] <- KeyMap.keys . fieldsOf <$> filesOf "daml.yaml" files =
      files{projectMap = Map.delete "daml.yaml" (projectMap files), projectPaths = Set.delete "daml.yaml" <$> projectPaths files}
  | otherwise = files

-- | The @daml.yaml@ of each package that a @multi-package.yaml@ the review
-- read lists, in the root or in a folder, which pins the package's own SDK.
packageFiles :: ProjectFiles -> [FilePath]
packageFiles files =
  [ normalise (takeDirectory path </> T.unpack package </> "daml.yaml")
  | (path, yaml) <- Map.toList (projectMap files)
  , takeFileName path == "multi-package.yaml"
  , package <- fromMaybe [] (damlPackages yaml)
  ]

-- | The package folders that a @multi-package.yaml@ lists under
-- @packages@. 'Nothing' when the file has no such list, or when one of the
-- folders is not a plain path inside the repository.
damlPackages :: Text -> Maybe [Text]
damlPackages yaml = case KeyMap.lookup "packages" (fieldsOf yaml) of
  Just (Array items) -> traverse folder (toList items)
  _ -> Nothing
  where
    folder = \case
      String path | insideRepository path -> Just path
      _ -> Nothing

-- | The folders of the Daml packages that the review builds by itself, of
-- those whose @daml.yaml@ it read: all that a project in the root lists, or
-- 'packageCap' at most when the root holds none. Those 'projectNeeded' are
-- not among them.
packageFolders :: ProjectFiles -> [FilePath]
packageFolders files
  | damlInRoot files = packages
  | otherwise = take packageCap packages
  where
    packages = packagesRead files \\ projectNeeded files

-- | The folders of the Daml packages whose @daml.yaml@ the review read.
packagesRead :: ProjectFiles -> [FilePath]
packagesRead = packagesAmong . Map.keys . projectMap

-- | The files of these Daml packages alone and, step by step, of the others
-- that build a DAR which one of them takes and the repository does not hold.
onlyPackages :: [FilePath] -> ProjectFiles -> ProjectFiles
onlyPackages wanted files = files{projectMap = Map.filterWithKey kept (projectMap files)}
  where
    kept path _ = takeDirectory path `elem` needed
    needed = withBuilders wanted
    withBuilders found = case [other | other <- packagesRead files, other `notElem` found, any (builds other) dars] of
      [] -> found
      others -> withBuilders (found <> others)
      where
        dars = darsNotHeld files found

-- | The folders of the packages whose @daml.yaml@ the review reads next, as a
-- package that it builds takes a DAR of theirs: 'neededCap' at most in all.
-- One past 'packageCap' can be among them, though it was read before.
neededPackages :: ProjectFiles -> [FilePath]
neededPackages files = take (neededCap - length named) (builders \\ (built <> named))
  where
    built = packageFolders files
    named = projectNeeded files
    builders = nubOrd (map buildIn (darBuilds files built))

-- | The builds of the DARs that these packages and those 'projectNeeded' take
-- from a package of the repository, each once. One whose path is not safe on
-- a command line is left out.
darBuilds :: ProjectFiles -> [FilePath] -> [DarBuild]
darBuilds files packages =
  [ DarBuild{buildDar = dar, buildIn = package, buildTakes = takenBy [package]}
  | dar <- nubOrd (takenBy (packages <> projectNeeded files))
  , insideRepository (T.pack dar)
  , Just package <- [builder dar]
  ]
  where
    builder = builderOf files
    takenBy = darsTaken files

-- | The folder of the package that builds a DAR, when the repository holds
-- that package and not the DAR. Given the files alone, it lists the packages
-- of the repository once for all DARs.
builderOf :: ProjectFiles -> FilePath -> Maybe FilePath
builderOf files = case projectPaths files of
  Nothing -> const Nothing
  Just paths ->
    let packages = packagesAmong (Set.toList paths)
     in \dar -> guard (Set.notMember dar paths) *> find (`builds` dar) packages

-- | The folders of the Daml packages among the paths of a repository.
packagesAmong :: [FilePath] -> [FilePath]
packagesAmong found = [takeDirectory path | path <- found, takeFileName path == "daml.yaml"]

-- | The Daml packages in folders that the review cannot build, of the
-- 'packageFolders' and those 'projectNeeded', each with the reason in words
-- that follow its name: a DAR that it takes or its source is not there. One
-- that takes the DAR of such a package is among them too. 'Left' gives the
-- first reason when all of the given packages are among them. There are none
-- in a project of the root, which says itself what it builds.
unbuildable :: ProjectFiles -> [FilePath] -> Either Text [(FilePath, Text)]
unbuildable files wanted
  | damlInRoot files = Right []
  | (_, why) : _ <- lacking, null (wanted \\ map fst lacking) = Left why
  | otherwise = Right lacking
  where
    lacking = lackingAmong (packageFolders files <> projectNeeded files)
    lackingAmong packages = case [(package, why) | package <- packages, Just why <- [lacks packages package]] of
      [] -> []
      found -> found <> lackingAmong (packages \\ map fst found)
    lacks packages package = darNotHeld files packages package <|> sourceNotHeld files [package]

-- | Why a package does not build together with these, in words that follow its
-- name: it takes a DAR that the repository does not hold and that none of them
-- builds. When a package that the review read has the name and the version of
-- that DAR, the words name it.
darNotHeld :: ProjectFiles -> [FilePath] -> FilePath -> Maybe Text
darNotHeld files packages package = notHeld <$> find (not . builtHere) (darsNotHeld files [package])
  where
    builtHere dar = any (`builds` dar) packages
    notHeld dar
      | elsewhere dar = taken <> ", which comes from a package that the review does not build"
      | Just folder <- lookup (T.pack (takeFileName dar)) madeIn =
          notAtCommit taken <> "; " <> T.pack folder <> " builds a DAR of that name, and the review runs no step that copies it" <> untested
      | otherwise = notAtCommit taken <> fetchWords name
      where
        taken = " takes " <> name
        name = T.pack dar
    -- another package of the repository builds it, such as one past a cap
    elsewhere = isJust . builderOf files
    madeIn = [(built, folder) | (folder, built) <- namedIn ownDar files (packagesRead files)]

-- | The DARs that these packages take and that the repository does not hold,
-- which are all of them when GitHub did not list its paths.
darsNotHeld :: ProjectFiles -> [FilePath] -> [FilePath]
darsNotHeld files = filter (`Set.notMember` fold (projectPaths files)) . darsTaken files

-- | What a reason adds once it has named a DAR that the repository does not
-- hold: that the project may fetch it, and what follows from that. It adds
-- nothing for a DAR in a @.daml\/dist@, which a build puts there.
fetchWords :: Text -> Text
fetchWords dar
  | ".daml/dist/" `T.isInfixOf` dar = ""
  | otherwise = "; the project may fetch it in a step that the review does not run" <> untested

-- | What a reason adds once it has named one of 'remoteDars' that the review
-- does not have.
remoteWords :: Text
remoteWords = ", which comes from outside the delivered repository and was not downloaded" <> untested

-- | What follows from a DAR that the review does not have.
untested :: Text
untested = ", so the review neither built nor tested the code that needs it"

-- | Whether the package in a folder builds the DAR at a path. A package
-- writes its DAR to its folder's @.daml\/dist@.
builds :: FilePath -> FilePath -> Bool
builds package = holds (package </> ".daml/dist")

-- | Why Daml packages do not build, when the repository does not hold the
-- source that one of them names, in words that follow that package's name. A
-- tool for Daml projects may keep a @daml.yaml@ with no Daml code beside it.
-- When GitHub did not list the paths, no source counts as missing.
sourceNotHeld :: ProjectFiles -> [FilePath] -> Maybe Text
sourceNotHeld files packages = do
  paths <- projectPaths files
  let held source = any (holds source) paths
  missing <- find (not . held) (pathsIn sourceOf files packages)
  pure (notAtCommit ("'s source is " <> T.pack missing))
  where
    sourceOf yaml = [source | Just (String source) <- [KeyMap.lookup "source" (fieldsOf yaml)]]

-- | The DARs that these packages take from another git repository or from a
-- registry, by their addresses, each with the folder of its package. None is
-- a file of the delivered repository: @dpm install package@ fetches them.
remoteDars :: ProjectFiles -> [FilePath] -> [(FilePath, Text)]
remoteDars = namedIn (filter (matches remoteDar) . dependenciesOf)

-- | The address of such a DAR, as a @daml.yaml@ writes it.
remoteDar :: Regex
remoteDar = regex "^(?:git:|oci://)"

-- | The DARs that these packages take, from the root.
darsTaken :: ProjectFiles -> [FilePath] -> [FilePath]
darsTaken = pathsIn darsOf

-- | The paths that the @daml.yaml@ of each package names, from the root.
pathsIn :: (Text -> [Text]) -> ProjectFiles -> [FilePath] -> [FilePath]
pathsIn named files packages = [resolve (package </> T.unpack path) | (package, path) <- namedIn named files packages]

-- | What the given function reads in the @daml.yaml@ of each package, with
-- the folder of the package.
namedIn :: (Text -> [Text]) -> ProjectFiles -> [FilePath] -> [(FilePath, Text)]
namedIn named files packages =
  [ (package, name)
  | package <- packages
  , Just yaml <- [filesOf (normalise (package </> "daml.yaml")) files]
  , name <- named yaml
  ]

-- | What a package needs, and that the repository lacks it.
notAtCommit :: Text -> Text
notAtCommit need = need <> ", which the repository does not hold at the delivered commit"

-- | The DAR files that a package's @daml.yaml@ takes from the repository, as
-- it writes them.
darsOf :: Text -> [Text]
darsOf yaml = [dar | dar <- dependenciesOf yaml, ".dar" `T.isSuffixOf` dar, not (matches remoteDar dar)]

-- | The file name of the DAR that a package builds: the name and the version
-- in its @daml.yaml@.
ownDar :: Text -> [Text]
ownDar yaml =
  [ name <> "-" <> version <> ".dar"
  | Just [String name, String version] <- [traverse (`KeyMap.lookup` fieldsOf yaml) ["name", "version"]]
  ]

-- | The dependencies that a package's @daml.yaml@ lists, as it writes them.
-- One that is written with the id of its main package is given by its @value@,
-- and a @git:@ with the parts of an address below it by its @url@ and the
-- @asset@ of a release.
dependenciesOf :: Text -> [Text]
dependenciesOf yaml =
  [ dependency
  | key <- ["dependencies", "data-dependencies"]
  , Just (Array items) <- [KeyMap.lookup key fields]
  , Just dependency <- map written (toList items)
  ]
  where
    fields = fieldsOf yaml
    written = \case
      String name -> Just name
      Object item
        | Just (String name) <- KeyMap.lookup "value" item -> Just name
        | Just (Object parts) <- KeyMap.lookup "git" item
        , Just (String url) <- KeyMap.lookup "url" parts ->
            Just ("git:" <> url <> mconcat ["?asset=" <> asset | Just (String asset) <- [KeyMap.lookup "asset" parts]])
      _ -> Nothing

-- | The top-level fields of a YAML file, none when it does not hold fields.
fieldsOf :: Text -> Object
fieldsOf yaml = case Yaml.decodeEither' (TE.encodeUtf8 yaml) of
  Right (Object fields) -> fields
  _ -> KeyMap.empty

-- | A path with each @..@ taken back, as the file system reads it, which
-- filepath's @normalise@ does not do.
resolve :: FilePath -> FilePath
resolve = joinPath . reverse . foldl' step [] . splitDirectories
  where
    step kept "." = kept
    step (part : kept) ".." | part /= ".." = kept
    step kept part = part : kept
