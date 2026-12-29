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
  , folderPlan
  , foldersPlan
  , withDaml
  , damlPackages
  , packageFolders
  , packageFiles
  , neededPackages
  , fetchWords
  ) where

import Control.Monad (guard)
import Data.Aeson (Object, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isAlphaNum, isAscii, isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (find, sortOn, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Yaml qualified as Yaml
import Dfreview.Regex (Regex, captures, regex)
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Plan.DamlNeeded (DarBuild (..), neededBuilds)
import Dfreview.Sandbox.Plan.DamlShim (damlShim)
import Dfreview.Sandbox.Project (ProjectFiles (..), damlFiles, damlInRoot, filesOf, foldersNotBuilt, hasFile, holds, insideRepository, neededCap, packageCap)
import Dfreview.Sandbox.Shell (shellQuote)
import System.FilePath (joinPath, normalise, splitDirectories, takeDirectory, takeFileName, (</>))
import Text.Read (readMaybe)

-- | The SDK versions that the project's root files and its packages pin,
-- each once. A version is read as text, so that @3.10@ is not read as a
-- number.
damlSdks :: ProjectFiles -> [Text]
damlSdks files = pinnedIn (damlFiles <> packageFiles files <> map (</> "daml.yaml") (projectNeeded files)) files

-- | The SDK versions that the Daml build files at these paths pin, each once.
pinnedIn :: [FilePath] -> ProjectFiles -> [Text]
pinnedIn paths files = nubOrd [version | path <- paths, Just [version] <- [captures sdkLine =<< filesOf path files]]

-- | The line of a Daml build file that pins the SDK.
sdkLine :: Regex
sdkLine = regex "(?m)^[ \\t]*sdk-version:[ \\t]*[\"']?([^\\s\"'#]+)"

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

-- | The plan for a Daml project, given the SDK versions built into the run
-- image.
--
-- A project with a @multi-package.yaml@ builds all its packages together
-- and then runs each package's tests in its own folder, so that one
-- package's failure does not hide the others' results. @dpm@ finds every
-- SDK in one folder, so when the packages pin several, or one that the
-- image does not have, all of them are installed in phase 1. A project
-- whose @multi-package.yaml@ gives 'damlPackages' no package is not run,
-- unless its root is a package itself, nor is one with a package whose
-- source the repository does not hold. A run of one of its packages that
-- the model asks for is refused for the same reason. When some packages are
-- 'projectNeeded', each DAR that a package takes is built before all else, in
-- the order of these needs.
damlPlan :: [Text] -> ProjectFiles -> LangPlan
damlPlan imageSdks files = case (damlSdks files, newest imageSdks) of
  (pinned, _)
    | Just old <- find isSdk2 pinned ->
        skipped ("the project pins Daml SDK " <> old <> ", and the test environment runs SDK 3 only")
    | not (all plainVersion pinned) ->
        skipped "the project pins a Daml SDK version that the review could not read"
    | isNothing folders ->
        skipped "the project's multi-package.yaml does not list its packages as plain paths inside the repository"
    | Just why <- sourceNotHeld files =<< folders ->
        skipped why
  (_, Nothing) -> skipped "the test environment's image has no Daml SDK"
  (pinned, Just imageSdk) ->
    (sdkPlan imageSdks imageSdk pinned)
      { langSetup = neededBuilds builtFirst
      , langBuild = build
      , langTest = ownCommands
      , langCommand = build <> " && dpm test"
      }
  where
    -- the project's own DARs too, since a needed package can take one of them;
    -- when none is needed, dpm builds the project's own in order by itself
    builtFirst = if null (projectNeeded files) then [] else foldMap (darBuilds files) folders
    packages = fromMaybe [] (damlPackages =<< filesOf "multi-package.yaml" files)
    -- of its packages, or the root alone where that is the one package
    folders
      | several = Just (map T.unpack packages)
      | hasFile "daml.yaml" files = Just ["."]
      | otherwise = Nothing
    several = not (null packages)
    build = if several then "dpm build --all" else "dpm build"
    ownCommands = case packages of
      [] -> [build, "dpm test"]
      _ ->
        [build, "dfr_failed=0"]
          <> ["{ echo '[dfreview] dpm test in " <> package <> "'; (cd " <> shellQuote package <> " && dpm test) || dfr_failed=1; }" | package <- packages]
          <> ["[ \"$dfr_failed\" = 0 ]"]

-- | Whether a version is one of SDK 2, which the image cannot run.
isSdk2 :: Text -> Bool
isSdk2 = T.isPrefixOf "2."

-- | A version that is safe on a command line.
plainVersion :: Text -> Bool
plainVersion = T.all (\c -> isAscii c && (isAlphaNum c || c `elem` (".-" :: String)))

-- | The SDK for packages that pin these versions, given the versions built
-- into the run image and the newest of them: the image's own when the
-- packages pin none or one that it has, else each pinned one, installed in
-- phase 1 in the one folder where @dpm@ looks.
sdkPlan :: [Text] -> Text -> [Text] -> LangPlan
sdkPlan imageSdks imageSdk pinned =
  emptyPlan
    { langEnv =
        [("DPM_HOME", home)]
          -- dpm has no build command for a package that pins no SDK, unless this names one
          <> [("DPM_SDK_VERSION", imageSdk) | null pinned]
          <> [("PATH", "/opt/dpm/" <> imageSdk <> "/bin:$PATH")]
    , langSources = ["daml" | not (null installed)]
    , langFetch = ["dpm install " <> sdk | sdk <- installed]
    }
  where
    (home, installed) = case pinned of
      [] -> ("/opt/dpm/" <> imageSdk, [])
      [sdk] | sdk `elem` imageSdks -> ("/opt/dpm/" <> sdk, [])
      _ -> ("/w/dpm", pinned)

-- | The plan with the Daml SDK beside its own tools when the repository
-- holds a Daml package, for a script of the repository, which may call
-- @dpm@, or @daml@ ('damlShim'). A plan that has the SDK gets that @daml@
-- alone. Every plan of a repository with a package that pins an SDK the
-- review does not run stays as it is.
withDaml :: [Text] -> ProjectFiles -> LangPlan -> LangPlan
withDaml imageSdks files plan = case newest imageSdks of
  Just imageSdk
    | not (null paths)
    , all runs pinned ->
        let sdk
              | isNothing (lookup "DPM_HOME" (langEnv plan)) = sdkPlan imageSdks imageSdk pinned
              | otherwise = emptyPlan
            -- in a command of its own, since both plans set PATH
            onPath = exports (langEnv sdk)
         in plan
              { langSources = langSources plan <> langSources sdk
              , -- a script may call no dpm, so a version that cannot be installed does not stop its run
                langFetch = langFetch plan <> onPath <> ["{ " <> install <> " || true; }" | install <- langFetch sdk]
              , langSetup = onPath <> damlShim <> langSetup plan
              }
  _ -> plan
  where
    paths = damlPaths files
    pinned = pinnedIn paths files
    runs version = plainVersion version && not (isSdk2 version)

-- | The paths of the Daml build files that the review read, in the root or
-- in a folder.
damlPaths :: ProjectFiles -> [FilePath]
damlPaths files = [path | path <- Map.keys (projectMap files), takeFileName path `elem` damlFiles]

-- | The plan for the Daml packages in folders of a repository whose root
-- holds no Daml project, if it has any: 'packageCap' at most, which phase 2
-- lists in a @multi-package.yaml@ of its own, so that they build and test as
-- the packages of a project with that file do. They are not run when one of
-- them, or of those 'projectNeeded', takes a DAR that the repository does not
-- hold and that none of these packages builds: a file its team fetches first,
-- or the DAR of a package that the review does not build. When a folder's
-- @multi-package.yaml@ was read but no package, the reason names the first
-- package that it lists, or is the one that 'damlPlan' gives for such a file
-- in the root.
foldersPlan :: [Text] -> ProjectFiles -> Maybe LangPlan
foldersPlan imageSdks files
  | damlInRoot files || null inFolders = Nothing
  | null packages, listed : _ <- packageFiles files = Just (skipped (notThere (takeDirectory listed)))
  | Just why <- darNotHeld files (packages <> projectNeeded files) = Just (skipped why)
  | otherwise = Just plan{langSetup = langSetup plan <> [writeLines "multi-package.yaml" listing]}
  where
    notThere package =
      "the project's multi-package.yaml lists " <> T.pack package <> ", where the repository holds no daml.yaml at the delivered commit"
    inFolders = damlPaths files
    packages = packageFolders files
    listing = "packages:" : ["  - ./" <> T.pack package | package <- packages]
    plan = damlPlan imageSdks files{projectMap = Map.insert "multi-package.yaml" (T.unlines listing) (projectMap files)}

-- | The plan for a command in the folder of one Daml package, when the root
-- holds no Daml project: what 'foldersPlan' gives for that package and those
-- that build the DARs it needs, so that no other package can stop the
-- command. A package that is 'projectNeeded' gets a command only when it is one
-- of the delivery's own, such as one past 'packageCap'. 'Nothing' when the
-- review did not read the package's @daml.yaml@.
folderPlan :: [Text] -> ProjectFiles -> FilePath -> Maybe LangPlan
folderPlan imageSdks files folder
  | package `elem` forDars && not own =
      Just (skipped ("the review builds the package in " <> T.pack package <> " only for the packages that take its DAR"))
  | package `elem` packages =
      foldersPlan imageSdks files{projectMap = Map.filterWithKey kept (projectMap files), projectNeeded = forDars \\ [package]}
  | otherwise = Nothing
  where
    package = resolve folder
    forDars = projectNeeded files
    own = package `elem` maybe [] (foldersNotBuilt (packageFolders files)) (projectPaths files)
    packages = packagesRead files
    kept path _ = takeDirectory path `elem` needed
    needed = withBuilders [package]
    -- these packages and, step by step, the others that build a DAR which one of them takes
    withBuilders found = case [other | other <- packages, other `notElem` found, any (builds other) dars] of
      [] -> found
      others -> withBuilders (found <> others)
      where
        dars = darsTaken files found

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

-- | Why Daml packages do not build together, when one of them takes a DAR
-- that the repository does not hold and that none of them builds.
darNotHeld :: ProjectFiles -> [FilePath] -> Maybe Text
darNotHeld files packages = notHeld <$> find (not . held) dars
  where
    notHeld dar
      | elsewhere dar = taken <> ", which comes from a package that the review does not build"
      | otherwise = notAtCommit taken <> fetchWords name
      where
        taken = "a Daml package takes " <> name
        name = T.pack dar
    dars = darsTaken files packages
    paths = fromMaybe Set.empty (projectPaths files)
    held dar = Set.member dar paths || any (`builds` dar) packages
    -- another package of the repository builds it, such as one past a cap
    elsewhere = isJust . builderOf files

-- | What a reason adds once it has named a DAR that the repository does not
-- hold: that the project may fetch it, and what follows from that. It adds
-- nothing for a DAR in a @.daml\/dist@, which a build puts there.
fetchWords :: Text -> Text
fetchWords dar
  | ".daml/dist/" `T.isInfixOf` dar = ""
  | otherwise =
      "; the project may fetch it in a step that the review does not run, "
        <> "so the review neither built nor tested the code that needs it"

-- | Whether the package in a folder builds the DAR at a path. A package
-- writes its DAR to its folder's @.daml\/dist@.
builds :: FilePath -> FilePath -> Bool
builds package = holds (package </> ".daml/dist")

-- | Why Daml packages do not build, when the repository does not hold the
-- source that one of them names. A tool for Daml projects may keep a
-- @daml.yaml@ with no Daml code beside it. When GitHub did not list the
-- paths, no source counts as missing.
sourceNotHeld :: ProjectFiles -> [FilePath] -> Maybe Text
sourceNotHeld files packages = do
  paths <- projectPaths files
  let held source = any (holds source) paths
  missing <- find (not . held) (pathsIn sourceOf files packages)
  pure (notAtCommit ("a Daml package's source is " <> T.pack missing))
  where
    sourceOf yaml = [source | Just (String source) <- [KeyMap.lookup "source" (fieldsOf yaml)]]

-- | The DARs that these packages take, from the root.
darsTaken :: ProjectFiles -> [FilePath] -> [FilePath]
darsTaken = pathsIn darsOf

-- | The paths that the @daml.yaml@ of each package names, from the root.
pathsIn :: (Text -> [Text]) -> ProjectFiles -> [FilePath] -> [FilePath]
pathsIn named files packages =
  [ resolve (package </> T.unpack path)
  | package <- packages
  , Just yaml <- [filesOf (normalise (package </> "daml.yaml")) files]
  , path <- named yaml
  ]

-- | What a package needs, and that the repository lacks it.
notAtCommit :: Text -> Text
notAtCommit need = need <> ", which the repository does not hold at the delivered commit"

-- | The plan of a Daml project that is not run, with the reason.
skipped :: Text -> LangPlan
skipped why = emptyPlan{langSkip = Just why}

-- | The DAR files that a package's @daml.yaml@ takes, as it writes them.
darsOf :: Text -> [Text]
darsOf yaml =
  [ dar
  | key <- ["dependencies", "data-dependencies"]
  , Just (Array items) <- [KeyMap.lookup key fields]
  , String dar <- toList items
  , ".dar" `T.isSuffixOf` dar
  ]
  where
    fields = fieldsOf yaml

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

-- | The newest of a list of versions, comparing their numbers.
newest :: [Text] -> Maybe Text
newest = listToMaybe . reverse . sortOn numbers
  where
    numbers :: Text -> [Int]
    numbers = mapMaybe (readMaybe . T.unpack . T.takeWhile isDigit) . T.splitOn "."
