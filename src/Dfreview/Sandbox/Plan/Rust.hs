-- | The planner for Rust projects: @cargo fetch@ in phase 1, then
-- @cargo test --offline --workspace@ in phase 2.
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

import Data.Char (isAlphaNum, isAscii, isDigit)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf, hasFile)
import Dfreview.Toml (keysAt, parseToml, textAt, textsAt)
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

-- | Whether a text is safe to use as the name of a toolchain, a component
-- or a target on a command line: ASCII letters, digits, dots, dashes and
-- underscores, starting with a letter or a digit so that it is never read
-- as an option.
validName :: Text -> Bool
validName name =
  not (T.null name)
    && T.length name <= 64
    && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("._-" :: String))) name
    && maybe False (\(first, _) -> isAscii first && isAlphaNum first) (T.uncons name)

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
      then Just ToolchainPin {pinChannel = channel, pinComponents = components, pinTargets = targets}
      else Nothing
  where
    plain channel = ToolchainPin {pinChannel = channel, pinComponents = [], pinTargets = []}

-- | The toolchain to install with rustup, if the image's own Rust will not
-- do: the one a toolchain file pins, or else the @rust-version@ of
-- @Cargo.toml@ when it is newer than the image's.
wantedToolchain :: ProjectFiles -> Maybe ToolchainPin
wantedToolchain files = case mapMaybe (`filesOf` files) ["rust-toolchain.toml", "rust-toolchain"] of
  file : _ -> toolchainPin file
  [] -> do
    version <- filesOf "Cargo.toml" files >>= parseToml >>= textAt ["package", "rust-version"]
    if validName version && numbers version > numbers imageRust
      then Just ToolchainPin {pinChannel = version, pinComponents = [], pinTargets = []}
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
    , langTest = ["cargo test --offline --workspace -- --show-output"]
    , langCommand = "cargo test"
    }
  where
    wanted = wantedToolchain files

-- | The rustup command that installs a pinned toolchain with its components
-- and targets. Every name in it has passed 'validName'.
installCommand :: ToolchainPin -> Text
installCommand pin =
  T.unwords $
    ["rustup toolchain install --no-self-update --profile minimal", pinChannel pin]
      <> concat [["--component", component] | component <- pinComponents pin]
      <> concat [["--target", target] | target <- pinTargets pin]
