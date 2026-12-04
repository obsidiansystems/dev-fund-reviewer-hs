-- | What a language planner answers: the two commands of a run, and the
-- words its title carries. Shared by every planner of
-- "Dfreview.Sandbox.Plan".
module Dfreview.Sandbox.Plan.Common
  ( LangPlan (..)
  , nodeToolchain
  , goToolchain
  , pythonToolchain
  , rustupToolchain
  ) where

import Data.Text (Text)

-- | One language's plan: the command that clones and fetches through the
-- session's proxy, the command that builds and tests offline, and the words
-- its title carries.
data LangPlan = LangPlan
  { langFetch :: Text
  , langTest :: Maybe Text
  , langWords :: Text
  }

-- | The toolchain lines of the run image. Each puts its tools first on
-- @PATH@, so a run uses the image's version, not one the delivery ships.

-- | Node 22 or 24, with the build headers @npm@'s native modules need.
nodeToolchain :: Int -> Text
nodeToolchain major
  | major >= 24 = "export PATH=/opt/toolchains/node24/bin:$PATH npm_config_nodedir=/opt/toolchains/node24 && "
  | otherwise = "export PATH=/opt/toolchains/node22/bin:$PATH npm_config_nodedir=/opt/toolchains/node22 && "

-- | Go 1.25 or 1.26, whichever is closer to the one @go.mod@ names; a newer
-- one is downloaded in phase 1 and found offline in phase 2.
goToolchain :: Int -> Text
goToolchain minor
  | minor >= 26 = "export PATH=/opt/toolchains/go126/bin:$PATH GOTOOLCHAIN=auto && "
  | otherwise = "export PATH=/opt/toolchains/go125/bin:$PATH GOTOOLCHAIN=auto && "

-- | Python 3.12 or 3.13. A Nix Python loads the native libraries of
-- manylinux wheels only through @LD_LIBRARY_PATH@.
pythonToolchain :: Int -> Text
pythonToolchain minor
  | minor >= 13 =
      "export PATH=/opt/toolchains/python313/bin:$PATH LD_LIBRARY_PATH=$NIX_LD_LIBRARY_PATH && "
  | otherwise =
      "export PATH=/opt/toolchains/python312/bin:$PATH LD_LIBRARY_PATH=$NIX_LD_LIBRARY_PATH && "

-- | Rust through rustup, always with the toolchain named here: rustup ranks
-- @RUSTUP_TOOLCHAIN@ above any toolchain file of the repository.
rustupToolchain :: Text -> Text
rustupToolchain toolchain =
  "export PATH=/opt/toolchains/rustup/bin:$PATH RUSTUP_HOME=/w/rustup RUSTUP_TOOLCHAIN="
    <> toolchain
    <> " && "
