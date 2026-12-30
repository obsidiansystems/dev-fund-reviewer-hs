-- | The planner for Rust projects: @cargo fetch@ in phase 1, then
-- @cargo test --offline --workspace@ in phase 2, with @--all-features@ when a
-- workflow of the repository runs the tests with it.
--
-- The run image has one Rust, 'imageRust'. A project that pins another
-- toolchain, or whose @rust-version@ is newer than the image's, gets that
-- toolchain from rustup in phase 1.
module Dfreview.Sandbox.Plan.Rust
  ( rustPlan
  , ToolchainPin (..)
  , toolchainPin
  , wantedToolchain
  , imageRust
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe, isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, matches, regex)
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf, hasFile, workflowsOf)
import Dfreview.Sandbox.Shell (validName)
import Dfreview.Text (joinedLines)
import Dfreview.Toml (keysAt, parseToml, tablesAt, textAt, textsAt)
import Text.Read (readMaybe)

-- | The version of Rust in the run image.
imageRust :: Text
imageRust = "1.95.0"

-- | The toolchain a repository pins in @rust-toolchain.toml@ or the older
-- @rust-toolchain@ file.
data ToolchainPin = ToolchainPin
  { pinChannel :: Text
  -- ^ A release such as @1.75.0@, or a channel such as @nightly-2026-01-01@.
  , pinComponents :: [Text]
  , pinTargets :: [Text]
  }
  deriving stock (Eq, Show)

-- | Read a toolchain file. The older form is one line with the channel's
-- name. The newer form is TOML with a @[toolchain]@ table.
--
-- The result is 'Nothing' unless the file is a plain pin: a channel, with
-- optional components, targets and profile, all with safe names. In
-- particular a file that sets @path@ is refused, because rustup would run
-- programs from that folder of the repository while the network is on. A
-- refused file is not used at all, and the image's Rust runs instead.
toolchainPin :: Text -> Maybe ToolchainPin
toolchainPin text = case T.lines (T.strip text) of
  [line] | validName (T.strip line) -> Just (plain (T.strip line))
  _ -> do
    table <- parseToml text
    channel <- textAt ["toolchain", "channel"] table
    let components = fromMaybe [] (textsAt ["toolchain", "components"] table)
        targets = fromMaybe [] (textsAt ["toolchain", "targets"] table)
        known = ["channel", "components", "targets", "profile"]
    if all (`elem` known) (keysAt ["toolchain"] table) && all validName (channel : components <> targets)
      then Just ToolchainPin{pinChannel = channel, pinComponents = components, pinTargets = targets}
      else Nothing
  where
    plain channel = ToolchainPin{pinChannel = channel, pinComponents = [], pinTargets = []}

-- | The toolchain to install with rustup, if the image's own Rust will not
-- do: the one a toolchain file pins, or else the @rust-version@ of
-- @Cargo.toml@ when it is newer than the image's.
wantedToolchain :: ProjectFiles -> Maybe ToolchainPin
wantedToolchain files = case mapMaybe (`filesOf` files) ["rust-toolchain.toml", "rust-toolchain"] of
  file : _ -> toolchainPin file
  [] -> do
    version <- filesOf "Cargo.toml" files >>= parseToml >>= textAt ["package", "rust-version"]
    if validName version && numbers version > numbers imageRust
      then Just ToolchainPin{pinChannel = version, pinComponents = [], pinTargets = []}
      else Nothing
  where
    numbers :: Text -> [Int]
    numbers = mapMaybe (readMaybe . T.unpack . T.takeWhile isDigit) . T.splitOn "."

-- | The plan for a Rust project.
--
-- A repository without @Cargo.lock@ gets one generated in phase 1, since
-- phase 2 cannot resolve versions offline. The tests run with
-- @--show-output@, which prints what each passing test printed, so that a
-- test which says it skipped its work can be counted.
rustPlan :: ProjectFiles -> LangPlan
rustPlan files =
  emptyPlan
    { langEnv = maybe [] (rustupToolchain . pinChannel) wanted
    , langSources = ["rust"]
    , langFetch =
        maybe [] (pure . installCommand) wanted
          <> ["cargo generate-lockfile" | not (hasFile "Cargo.lock" files)]
          <> ["cargo fetch"]
    , langTest = ["cargo test --offline --workspace" <> features <> " -- --show-output"]
    , langCommand = "cargo test" <> features
    , langMembers = workspaceMembers files
    }
  where
    wanted = wantedToolchain files
    features = if testsAllFeatures files then " --all-features" else ""

-- | Whether a workflow of the repository runs the tests of all packages with
-- all features. A project need not build with all of them at once, so only its
-- own command says that it does.
testsAllFeatures :: ProjectFiles -> Bool
testsAllFeatures = any (any (matches allFeaturesTest) . commandsOf) . workflowsOf

-- | The commands that the steps of a workflow run, each on one line, also when
-- a backslash joins several. The image's Rust refuses what needs nightly Rust.
-- So a step whose @if@ names nightly, even to rule it out, does not count, and
-- of the others only those before the first that names nightly do, since that
-- one can install it for the rest of the job.
commandsOf :: Text -> [Text]
commandsOf workflow =
  [ T.unwords command
  | Just (Object jobs) <- [KeyMap.lookup "jobs" (fieldsOf workflow)]
  , Object job <- toList jobs
  , Just (Array steps) <- [KeyMap.lookup "steps" job]
  , let others = [step | Object step <- toList steps, not (any namesNightly (KeyMap.lookup "if" step))]
  , step <- takeWhile (not . any namesNightly) others
  , Just (String script) <- [KeyMap.lookup "run" step]
  , command <- joinedLines script
  ]

-- | Whether a value of a workflow names nightly Rust, in its text or in one of
-- its fields.
namesNightly :: Value -> Bool
namesNightly = \case
  String text -> "nightly" `T.isInfixOf` text
  Object fields -> any namesNightly fields
  _ -> False

-- | A line that runs @cargo test@ or @cargo nextest run@ on all packages with
-- all features, and not on nightly Rust, which a @-Z@ flag needs. What follows a
-- @#@ is a comment, and a flag that follows another command is not one of the
-- tests'. A flag that comes from the workflow's matrix is not seen. Each part has
-- a limit, as PCRE gives up on a long line that has too many ways to try.
allFeaturesTest :: Regex
allFeaturesTest =
  regex ("^[^#]{0,500}\\bcargo (?:\\+(?!nightly)" <> arguments <> " )?(?:test|nextest run)\\b(?!" <> arguments <> notAll <> ")" <> arguments <> "\\s--all-features\\b")
  where
    arguments = "[^#&|;]{0,500}"
    notAll = "\\s(?:-[pZ]|--(?:package|exclude|manifest-path)\\b)"

-- | The packages of the project's own workspace, which its lock file names
-- without a @source@, since cargo downloads none of them. None when the
-- repository has no lock file.
workspaceMembers :: ProjectFiles -> [Text]
workspaceMembers files = maybe [] members (filesOf "Cargo.lock" files >>= parseToml)
  where
    members = filter validName . mapMaybe (textAt ["name"]) . filter (isNothing . textAt ["source"]) . tablesAt ["package"]

-- | The rustup command that installs a pinned toolchain with its components
-- and targets. Every name in it has passed 'validName'.
installCommand :: ToolchainPin -> Text
installCommand pin =
  T.unwords $
    ["rustup toolchain install --no-self-update --profile minimal", pinChannel pin]
      <> concat [["--component", component] | component <- pinComponents pin]
      <> concat [["--target", target] | target <- pinTargets pin]
