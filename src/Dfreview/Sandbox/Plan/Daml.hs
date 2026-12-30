-- | The planner for Daml projects: @dpm build@ and @dpm test@ with the SDK
-- the project pins.
--
-- The run image has one or more Daml SDKs built in, under
-- @\/opt\/dpm\/\<version\>@. A project that pins another 3.x version gets it
-- installed by @dpm install@ in phase 1. There @dpm install package@ also
-- fetches the DARs that a package takes from another repository or from a
-- registry. A project that pins an SDK 2.x is not run: that needs the older
-- @daml@ assistant, which the image does not have.
module Dfreview.Sandbox.Plan.Daml
  ( damlPlan
  , folderPlan
  , foldersPlan
  , withDaml
  ) where

import Data.Char (isAlphaNum, isAscii, isDigit)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find, sortOn, (\\))
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, captures, regex)
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Plan.DamlNeeded (neededBuilds)
import Dfreview.Sandbox.Plan.DamlPackages (damlPackages, darBuilds, onlyPackages, packageFiles, packageFolders, packagesRead, remoteDars, resolve, sourceNotHeld, unbuildable)
import Dfreview.Sandbox.Plan.DamlShim (damlShim)
import Dfreview.Sandbox.Project (ProjectFiles (..), damlFiles, damlInRoot, filesOf, foldersNotBuilt, hasFile)
import Dfreview.Sandbox.Shell (shellQuote)
import System.FilePath (takeDirectory, takeFileName, (</>))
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
-- the order of these needs. Packages that a @multi-package.yaml@ lists are
-- built in the step between the phases first, since those of a large project
-- can take more than a third of a step. @dpm build --all@ makes no unchanged
-- one again, so phase 2 then has its time for the tests. A single package is
-- built in phase 2 alone, since @dpm build@ makes it anew each time.
damlPlan :: [Text] -> ProjectFiles -> LangPlan
damlPlan imageSdks files = case (damlSdks files, newestFirst imageSdks) of
  (pinned, _)
    | Just old <- find isSdk2 pinned ->
        skipped ("the project pins Daml SDK " <> old <> ", and the test environment runs SDK 3 only")
    | not (all plainVersion pinned) ->
        skipped "the project pins a Daml SDK version that the review could not read"
    | isNothing folders ->
        skipped "the project's multi-package.yaml does not list its packages as plain paths inside the repository"
    | Just why <- sourceNotHeld files =<< folders ->
        lacking why
  (_, Nothing) -> skipped "the test environment's image has no Daml SDK"
  (pinned, Just sdks) ->
    (sdkPlan sdks pinned (remoteDars files (concat folders <> needed)))
      { langPackages = [build | several]
      , langSetup = neededBuilds builtFirst
      , langBuild = build
      , langTest = ownCommands
      , langCommand = build <> " && dpm test"
      }
  where
    -- the project's own DARs too, since a needed package can take one of them;
    -- when none is needed, dpm builds the project's own in order by itself
    builtFirst = if null needed then [] else foldMap (darBuilds files) folders
    -- the packages that are built only for their DARs
    needed = projectNeeded files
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
-- into the run image, the newest first: the image's own when the packages pin
-- none or one that it has, else each pinned one, installed in phase 1 in the
-- one folder where @dpm@ looks. Phase 1 also fetches the DARs that the
-- packages take from outside the repository ('remoteDars'). @dpm@ keeps them
-- in that folder too, and the image's cannot be written to, so then the SDK is
-- installed whether the image has it or not.
sdkPlan :: NonEmpty Text -> [Text] -> [(FilePath, Text)] -> LangPlan
sdkPlan imageSdks@(imageSdk :| _) pinned remote =
  emptyPlan
    { langEnv =
        [("DPM_HOME", home)]
          -- dpm has no build command for a package that pins no SDK, unless this names one
          <> [("DPM_SDK_VERSION", imageSdk) | null pinned]
          <> [("PATH", "/opt/dpm/" <> imageSdk <> "/bin:$PATH")]
    , -- dpm asks GitHub's API for the assets of a release
      langSources = ["daml" | not (null installed)] <> ["github-api" | any (T.isInfixOf "asset=" . snd) remote]
    , langFetch = ["dpm install " <> sdk | sdk <- installed] <> map fetchIn (nubOrd (map fst remote))
    }
  where
    sdks = if null pinned then [imageSdk] else pinned
    (home, installed) = case sdks of
      [sdk] | null remote, sdk `elem` imageSdks -> ("/opt/dpm/" <> sdk, [])
      _ -> ("/w/dpm", sdks)
    -- not in the package's folder, where dpm fetches for every package that a
    -- multi-package.yaml above it lists, also for one that the plan leaves out
    fetchIn package = "(cd /w && DAML_PACKAGE=" <> shellQuote (T.pack ("/w/src" </> package)) <> " dpm install package)"

-- | The plan with the Daml SDK beside its own tools when the repository
-- holds a Daml package, for a script of the repository, which may call
-- @dpm@, or @daml@ ('damlShim'). A plan that has the SDK gets that @daml@
-- alone. Every plan of a repository with a package that pins an SDK the
-- review does not run stays as it is.
withDaml :: [Text] -> ProjectFiles -> LangPlan -> LangPlan
withDaml imageSdks files plan = case newestFirst imageSdks of
  Just sdks
    | not (null paths)
    , all runs pinned ->
        let sdk
              | isNothing (lookup "DPM_HOME" (langEnv plan)) = sdkPlan sdks pinned (remoteDars files (packagesRead files))
              | otherwise = emptyPlan
            -- in a command of its own, since both plans set PATH
            onPath = exports (langEnv sdk)
         in plan
              { langSources = langSources plan <> langSources sdk
              , -- a script may call no dpm, so an SDK or a DAR that cannot be fetched does not stop its run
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
-- holds no Daml project, if it has any: for the 'packageFolders'. When a
-- folder's @multi-package.yaml@ was read but no package, the reason names the
-- first package that it lists, or is the one that 'damlPlan' gives for such a
-- file in the root.
foldersPlan :: [Text] -> ProjectFiles -> Maybe LangPlan
foldersPlan imageSdks files
  | damlInRoot files || null (damlPaths files) = Nothing
  | null packages, listed : _ <- packageFiles files = Just (skipped (notThere (takeDirectory listed)))
  | otherwise = Just (packagesPlan imageSdks files packages)
  where
    notThere package =
      "the project's multi-package.yaml lists " <> T.pack package <> ", where the repository holds no daml.yaml at the delivered commit"
    packages = packageFolders files

-- | The plan for these packages in folders, with those that build the DARs
-- they need and without the 'unbuildable' ones. Phase 2 lists them in a
-- @multi-package.yaml@ of its own, so that they build and test as the
-- packages of a project with that file do. As there, one that pins an SDK
-- which the review does not run stops them all.
packagesPlan :: [Text] -> ProjectFiles -> [FilePath] -> LangPlan
packagesPlan imageSdks files packages = either lacking (without . map fst) (unbuildable files packages)
  where
    without others = plan{langSetup = langSetup plan <> [writeLines "multi-package.yaml" listing]}
      where
        built = onlyPackages (packages \\ others) files
        listing = "packages:" : ["  - ./" <> T.pack package | package <- packageFolders built]
        plan = damlPlan imageSdks built{projectMap = Map.insert "multi-package.yaml" (T.unlines listing) (projectMap built)}

-- | The plan for a command in the folder of one Daml package, when the root
-- holds no Daml project: that of the package and of those that build the DARs
-- it needs, so that no other package can stop the command. A package that is
-- 'projectNeeded' gets a command only when it is one of the delivery's own,
-- such as one past 'packageCap'. 'Nothing' when the review did not read the
-- package's @daml.yaml@.
folderPlan :: [Text] -> ProjectFiles -> FilePath -> Maybe LangPlan
folderPlan imageSdks files folder
  | package `elem` forDars && not own =
      Just (skipped ("the review builds the package in " <> T.pack package <> " only for the packages that take its DAR"))
  | package `elem` packagesRead files =
      Just (packagesPlan imageSdks (onlyPackages [package] files){projectNeeded = forDars \\ [package]} [package])
  | otherwise = Nothing
  where
    package = resolve folder
    forDars = projectNeeded files
    own = package `elem` maybe [] (foldersNotBuilt (packageFolders files)) (projectPaths files)

-- | The plan of a Daml project that is not run, with the reason.
skipped :: Text -> LangPlan
skipped why = emptyPlan{langSkip = Just why}

-- | The same for what a package lacks, in words that follow its name.
lacking :: Text -> LangPlan
lacking why = skipped ("a Daml package" <> why)

-- | These versions with the newest first, comparing their numbers.
newestFirst :: [Text] -> Maybe (NonEmpty Text)
newestFirst = nonEmpty . reverse . sortOn numbers
  where
    numbers :: Text -> [Int]
    numbers = mapMaybe (readMaybe . T.unpack . T.takeWhile isDigit) . T.splitOn "."
