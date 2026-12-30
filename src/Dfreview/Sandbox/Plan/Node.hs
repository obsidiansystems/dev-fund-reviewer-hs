-- | The planner for Node projects.
--
-- The package manager is npm, pnpm or Yarn 2 and later, chosen by the lock
-- file, by the @packageManager@ field of @package.json@ and by the release
-- that @.yarnrc.yml@ points at. Phase 1 installs the dependencies without
-- running any package's scripts. Phase 2 runs those scripts offline, then
-- the project's build script if it has one, then its tests.
module Dfreview.Sandbox.Plan.Node
  ( nodePlan
  , Manager (..)
  , managerOf
  , nodeMajor
  , npmFetch
  , layoutSetting
  , scriptRun
  , neitherScript
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..), decodeStrict')
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isDigit)
import Data.Foldable (asum)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Regex (Regex, capture, regex)
import Dfreview.Sandbox.Output.Counts (ownBuild)
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf, hasFile, nodeVersionFiles)
import Dfreview.Sandbox.Shell (shellQuote)
import Text.Read (readMaybe)

-- | The package manager a project uses. Yarn carries its major version,
-- because the option that skips build scripts changed name after 2, and its
-- release when only @.yarnrc.yml@ names it, which corepack does not read.
data Manager = Npm | Pnpm | Yarn Int (Maybe Text)
  deriving stock (Eq, Show)

-- | The top-level fields of @package.json@ and its scripts. 'Nothing' when
-- the file is not there or is not a JSON object.
packageJson :: ProjectFiles -> Maybe ([(Text, Value)], [(Text, Text)])
packageJson files = do
  Object object <- decodeStrict' . TE.encodeUtf8 =<< filesOf "package.json" files
  let fields = [(Key.toText key, value) | (key, value) <- KeyMap.toList object]
      scripts = case lookup "scripts" fields of
        Just (Object entries) -> [(Key.toText key, script) | (key, String script) <- KeyMap.toList entries, not (T.null (T.strip script))]
        _ -> []
  pure (fields, scripts)

-- | The major version of Node that the project's @.nvmrc@ or
-- @.node-version@ names, by its number or as one of 'ltsLines', or else the
-- first that its @engines@ field asks for; 22 when none of them names one.
nodeMajor :: ProjectFiles -> [(Text, Value)] -> Int
nodeMajor files fields =
  fromMaybe 22 (asum (map (majorIn =<<) (map (`filesOf` files) nodeVersionFiles <> [engine])))
  where
    engine = do
      Object engines <- lookup "engines" fields
      String range <- KeyMap.lookup "node" engines
      pure range
    -- a .nvmrc can have comments and blank lines
    majorIn text = asum [lookup name ltsLines <|> number name | line <- T.lines text, let name = T.strip (T.takeWhile (/= '#') line)]
    number = readMaybe . T.unpack . T.takeWhile isDigit . T.dropWhile (`elem` (">=^~v \t" :: String))

-- | The LTS lines of Node that the image holds, by the names that nvm takes.
ltsLines :: [(Text, Int)]
ltsLines = [("lts/jod", 22), ("lts/krypton", 24), ("lts/lithium", 26)]

-- | Which package manager the project uses: pnpm when it has pnpm's lock
-- file or names pnpm in @packageManager@; Yarn when the release of Yarn that
-- @packageManager@ names is 2 or later, or the one that @.yarnrc.yml@ points
-- at in a project with no @packageManager@ and no lock file of npm's; else
-- npm. Yarn 1 projects are installed with npm.
managerOf :: ProjectFiles -> [(Text, Value)] -> Manager
managerOf files fields
  | hasFile "pnpm-lock.yaml" files || isJust (named "pnpm@") = Pnpm
  | Just major <- majorOf =<< named "yarn@" <|> pointed, major >= 2 = Yarn major pointed
  | otherwise = Npm
  where
    packageManager = lookup "packageManager" fields
    named prefix = case packageManager of
      Just (String manager) -> T.stripPrefix prefix manager
      _ -> Nothing
    -- a project that has moved to npm can still hold its old .yarnrc.yml
    pointed
      | npmLocked files || isJust packageManager = Nothing
      | otherwise = capture yarnPath =<< filesOf ".yarnrc.yml" files
    majorOf = readMaybe . T.unpack . T.takeWhile isDigit

-- | Whether the project has npm's lock file, under either of its names.
npmLocked :: ProjectFiles -> Bool
npmLocked files = hasFile "package-lock.json" files || hasFile "npm-shrinkwrap.json" files

-- | The Yarn release that a @.yarnrc.yml@ points at, which @yarn set version@
-- writes as @.yarn\/releases\/yarn-4.1.0.cjs@. It takes only characters that
-- are safe on a command line.
yarnPath :: Regex
yarnPath = regex "^yarnPath:.*yarn-([0-9]+\\.[0-9]+\\.[0-9]+(?:-[0-9A-Za-z.-]+)?)\\.c?js"

-- | The plan for a Node project, or 'Nothing' when @package.json@ is not
-- there or cannot be read.
nodePlan :: ProjectFiles -> Maybe LangPlan
nodePlan files = do
  (fields, scripts) <- packageJson files
  let manager = managerOf files fields
      -- `npm init` writes a test script that only prints an error
      hasTest = maybe False (not . T.isInfixOf "no test specified") (lookup "test" scripts)
      hasBuild = isJust (lookup "build" scripts)
      (shown, own) = ownCommands manager hasBuild hasTest
  pure
    emptyPlan
      { langEnv = nodeToolchain (nodeMajor files fields)
      , langSources = if manager == Npm || manager == Pnpm then ["npm"] else ["npm", "yarn"]
      , langFetch = [ownLine neitherScript | null own] <> shims manager <> [keepLayout, install manager files]
      , langSetup = [shimsOnPath | manager /= Npm] <> offlineSetup manager files <> [setupDone]
      , langBuild = if hasBuild then buildScript manager else ""
      , langTest = own
      , langCommand = shown
      }

-- | pnpm and Yarn are started through corepack, which every Node of the
-- image has. Scripts in @package.json@ may call them by name, so corepack's
-- shims go into a folder that is put on the @PATH@. A Yarn release that only
-- @.yarnrc.yml@ names is installed as corepack's default, which both phases
-- then run. Corepack's own default is the latest Yarn 1.
shims :: Manager -> [Text]
shims = \case
  Npm -> []
  manager ->
    withShims ["corepack enable --install-directory /w/shims"]
      <> ["corepack install -g yarn@" <> release | Yarn _ (Just release) <- [manager]]

-- | Write the layout settings of the project's held @.npmrc@ in its place
-- for the install of phase 1. Without them the install can fail, or lay out
-- @node_modules@ so that the project does not build. Phase 2 puts the whole
-- file back.
keepLayout :: Text
keepLayout = "if [ -f " <> held <> " ]; then grep -E '" <> layoutSetting <> "' " <> held <> " > .npmrc || true; fi"
  where
    -- the file held from the folder the install runs in, the root or a project's own
    held = "\"/w/held${PWD#/w/src}/.npmrc\""

-- | A line of a @.npmrc@ that says how npm or pnpm lays out
-- @node_modules@ or resolves peer dependencies and workspace packages. No
-- such setting names a registry, a credential, a proxy, a script or a path.
layoutSetting :: Text
layoutSetting = "^[[:space:]]*(" <> T.intercalate "|" settings <> ")[[:space:]]*$"
  where
    settings =
      [ "(" <> T.intercalate "|" switches <> ")" <> is "true|false"
      , "link-workspace-packages" <> is "true|false|deep"
      , "node-linker" <> is "isolated|hoisted|pnp"
      , "install-strategy" <> is "hoisted|nested|shallow|linked"
      , "resolution-mode" <> is "highest|time-based|lowest-direct"
      , "(public-)?hoist-pattern\\[\\]" <> is "[A-Za-z0-9@/*._!-]+"
      ]
    is values = "[[:space:]]*=[[:space:]]*(" <> values <> ")"
    switches =
      [ "auto-install-peers"
      , "dedupe-direct-deps"
      , "dedupe-injected-deps"
      , "dedupe-peer-dependents"
      , "exclude-links-from-lockfile"
      , "hoist"
      , "hoist-workspace-packages"
      , "inject-workspace-packages"
      , "install-links"
      , "legacy-peer-deps"
      , "prefer-workspace-packages"
      , "resolve-peers-from-workspace-root"
      , "shamefully-hoist"
      , "shared-workspace-lockfile"
      , "strict-peer-dependencies"
      , "strict-peer-deps"
      , "symlink"
      ]

-- | The install of phase 1. It follows the lock file exactly when there is
-- one. When @npm ci@ fails, as it does on a lock file out of step with
-- @package.json@, @npm install@ runs and brings the lock file up to date, so
-- that the run still builds and tests the delivered code. It never runs a
-- package's install scripts: those would be code from the internet running
-- while the network is reachable.
install :: Manager -> ProjectFiles -> Text
install manager files = case manager of
  Npm ->
    if npmLocked files
      then "{ " <> npmFetch "ci" <> " || { " <> ownLine "npm ci failed, so npm install runs" <> "; " <> npmFetch "install" <> "; }; }"
      else npmFetch "install"
  Pnpm ->
    T.unwords (["corepack pnpm install"] <> ["--frozen-lockfile" | hasFile "pnpm-lock.yaml" files] <> ["--ignore-scripts", "--ignore-pnpmfile"])
  Yarn major _ ->
    T.unwords ["corepack yarn install", yarnLock files, if major == 2 then "--skip-builds" else "--mode=skip-build"]

-- | npm's @ci@ or @install@ as phase 1 runs it, without any package's
-- scripts.
npmFetch :: Text -> Text
npmFetch command = "npm " <> command <> " --ignore-scripts --no-audit --no-fund"

yarnLock :: ProjectFiles -> Text
yarnLock files = if hasFile "yarn.lock" files then "--immutable" else "--no-immutable"

-- | The first commands of phase 2: run the install scripts that phase 1
-- skipped, now that there is no network.
offlineSetup :: Manager -> ProjectFiles -> [Text]
offlineSetup manager files = case manager of
  Npm -> ["npm rebuild", "npm run --if-present prepare"]
  Pnpm -> ["corepack pnpm rebuild", "corepack pnpm run --if-present prepare"]
  Yarn{} -> ["corepack yarn install " <> yarnLock files]

-- | How each package manager is started.
toolOf :: Manager -> Text
toolOf = \case
  Npm -> "npm"
  Pnpm -> "corepack pnpm"
  Yarn{} -> "corepack yarn"

-- | The project's own build script.
buildScript :: Manager -> Text
buildScript manager = toolOf manager <> " run build"

-- | A script of @package.json@ that the model asked for, as the review's
-- comment shows it and as it runs, or 'Nothing' when there is no such
-- script. The project's own package manager runs it, 'afterBuild' of the
-- project's plan. The comment shows the script alone: the repository's own
-- run shows the build.
scriptRun :: ProjectFiles -> LangPlan -> Text -> Maybe (Text, Text)
scriptRun files plan script = do
  (fields, scripts) <- packageJson files
  _ <- lookup script scripts
  let asked = toolOf (managerOf files fields) <> " run " <> shellQuote script
  pure (asked, if script == "build" then asked else afterBuild plan asked)

-- | The project's own build and test scripts, as the review's comment shows
-- them and as they run. Of a project with neither, only the dependencies are
-- downloaded, and the comment shows that install and says why.
ownCommands :: Manager -> Bool -> Bool -> (Text, [Text])
ownCommands manager hasBuild hasTest
  | hasBuild && hasTest = (build <> "; " <> test, [buildThen ownBuild build test])
  | hasTest = (test, [test])
  | hasBuild = (build, [build])
  | otherwise = (toolOf manager <> " install", [])
  where
    build = buildScript manager
    test = toolOf manager <> " test"

-- | What phase 1 prints of a project with neither script.
-- "Dfreview.Sandbox.Output" reads it.
neitherScript :: Text
neitherScript = "package.json has no script named build or test that the review runs"
