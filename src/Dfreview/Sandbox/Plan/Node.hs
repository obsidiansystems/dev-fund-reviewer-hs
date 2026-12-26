-- | The planner for Node projects.
--
-- The package manager is npm, pnpm or Yarn 2 and later, chosen by the lock
-- file and by the @packageManager@ field of @package.json@. Phase 1
-- installs the dependencies without running any package's scripts. Phase 2
-- runs those scripts offline, then the project's build script if it has
-- one, then its tests.
module Dfreview.Sandbox.Plan.Node
  ( nodePlan
  , Manager (..)
  , managerOf
  , nodeMajor
  , npmFetch
  , layoutSetting
  , buildExited
  ) where

import Data.Aeson (Value (..), decodeStrict')
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isDigit)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf, hasFile)
import Text.Read (readMaybe)

-- | The package manager a project uses. Yarn carries its major version,
-- because the option that skips build scripts changed name after 2.
data Manager = Npm | Pnpm | Yarn Int
  deriving stock (Eq, Show)

-- | A line the build step prints with its exit code, between the build and
-- the tests. "Dfreview.Sandbox.Output" reads it.
buildExited :: Text
buildExited = "echo '[dfreview] build exited' $?"

-- | Run the build, print its exit code, and run the tests whatever the
-- build did. A project's tests often read what its build writes, and a
-- failed build then shows in both.
buildThenTest :: Text -> Text -> Text
buildThenTest build test = "{ " <> build <> "; " <> buildExited <> "; } && " <> test

-- | The top-level fields of @package.json@ and its scripts. 'Nothing' when
-- the file is not a JSON object.
packageJson :: Text -> Maybe ([(Text, Value)], [(Text, Text)])
packageJson json = do
  Object object <- decodeStrict' (TE.encodeUtf8 json)
  let fields = [(Key.toText key, value) | (key, value) <- KeyMap.toList object]
      scripts = case lookup "scripts" fields of
        Just (Object entries) -> [(Key.toText key, script) | (key, String script) <- KeyMap.toList entries, not (T.null (T.strip script))]
        _ -> []
  pure (fields, scripts)

-- | The major version of Node the project's @engines@ field asks for; 22
-- when it names none.
nodeMajor :: [(Text, Value)] -> Int
nodeMajor fields = fromMaybe 22 $ do
  Object engines <- lookup "engines" fields
  String range <- KeyMap.lookup "node" engines
  readMaybe (T.unpack (T.takeWhile isDigit (T.dropWhile (`elem` (">=^~v \t" :: String)) range)))

-- | Which package manager the project uses: pnpm when it has pnpm's lock
-- file or names pnpm in @packageManager@; Yarn when @packageManager@ names
-- Yarn 2 or later, or @.yarnrc.yml@ points at a Yarn release; else npm.
-- Yarn 1 projects are installed with npm.
managerOf :: ProjectFiles -> [(Text, Value)] -> Manager
managerOf files fields
  | hasFile "pnpm-lock.yaml" files || isJust (named "pnpm@") = Pnpm
  | Just major <- named "yarn@" >>= majorOf, major >= 2 = Yarn major
  | Just major <- yarnPathMajor = Yarn major
  | otherwise = Npm
  where
    named prefix = case lookup "packageManager" fields of
      Just (String manager) -> T.stripPrefix prefix manager
      _ -> Nothing
    majorOf = readMaybe . T.unpack . T.takeWhile isDigit
    -- `yarn set version` writes the release as .yarn/releases/yarn-4.1.0.cjs
    yarnPathMajor = do
      config <- filesOf ".yarnrc.yml" files
      line <- find (T.isPrefixOf "yarnPath:") (T.lines config)
      majorOf (snd (T.breakOnEnd "yarn-" line))

-- | The plan for a Node project, or 'Nothing' when @package.json@ is not
-- there or cannot be read.
nodePlan :: ProjectFiles -> Maybe LangPlan
nodePlan files = do
  (fields, scripts) <- packageJson =<< filesOf "package.json" files
  let manager = managerOf files fields
      -- `npm init` writes a test script that only prints an error
      hasTest = maybe False (not . T.isInfixOf "no test specified") (lookup "test" scripts)
      hasBuild = isJust (lookup "build" scripts)
  pure
    emptyPlan
      { langEnv = nodeToolchain (nodeMajor fields)
      , langSources = if manager == Npm || manager == Pnpm then ["npm"] else ["npm", "yarn"]
      , langFetch = shims manager <> [keepLayout, install manager files]
      , langSetup = shimsOnPath manager <> offlineSetup manager files <> [setupDone]
      , langTest = ownCommands manager hasBuild hasTest
      , langCommand = toolOf manager <> (if hasTest then " test" else " run build")
      }

-- | pnpm and Yarn are started through corepack, which comes with Node.
-- Scripts in @package.json@ may call them by name, so corepack's shims go
-- into a folder that is put on the @PATH@.
shims :: Manager -> [Text]
shims = \case
  Npm -> []
  _ -> ["mkdir -p /w/shims", "corepack enable --install-directory /w/shims"] <> shimsOnPath Pnpm

shimsOnPath :: Manager -> [Text]
shimsOnPath = \case
  Npm -> []
  _ -> ["export PATH=/w/shims:$PATH"]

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
    let locked = hasFile "package-lock.json" files || hasFile "npm-shrinkwrap.json" files
     in if locked
          then "{ " <> npmFetch "ci" <> " || { echo '[dfreview] npm ci failed, so npm install runs'; " <> npmFetch "install" <> "; }; }"
          else npmFetch "install"
  Pnpm ->
    T.unwords (["corepack pnpm install"] <> ["--frozen-lockfile" | hasFile "pnpm-lock.yaml" files] <> ["--ignore-scripts", "--ignore-pnpmfile"])
  Yarn major ->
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
  Yarn _ -> ["corepack yarn install " <> yarnLock files]

-- | How each package manager is started.
toolOf :: Manager -> Text
toolOf = \case
  Npm -> "npm"
  Pnpm -> "corepack pnpm"
  Yarn _ -> "corepack yarn"

-- | The project's own build and test scripts.
ownCommands :: Manager -> Bool -> Bool -> [Text]
ownCommands manager hasBuild hasTest
  | hasBuild && hasTest = [buildThenTest build test]
  | hasTest = [test]
  | hasBuild = [build]
  | otherwise = []
  where
    build = toolOf manager <> " run build"
    test = toolOf manager <> " test"
