-- | What a language planner decides, and the toolchains of the run image.
--
-- A planner reads a repository's build files, or the package versions that
-- the delivery report claims, and answers with a 'LangPlan'. It does not
-- write whole shell command lines. "Dfreview.Sandbox.Plan" puts the pieces
-- together in one place, so every run starts in the cloned repository, or
-- in the empty project of the claimed package versions, with its toolchain
-- on the @PATH@, whichever language it is.
module Dfreview.Sandbox.Plan.Common
  ( LangPlan (..)
  , emptyPlan
  , chain
  , exports
  , writeLines
  , shimsOnPath
  , withShims
  , buildThen
  , afterBuild
  , ownLine
  , setupDone
  , nodeToolchain
  , goToolchain
  , pythonToolchain
  , rustupToolchain
  , javaToolchain
  , fieldsOf
  ) where

import Data.Aeson (Object, Value (..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Yaml qualified as Yaml
import Dfreview.Sandbox.Output.Counts (buildBeforeScript)
import Dfreview.Sandbox.Shell (shellQuote)

-- | One language's plan for a repository, or for the package versions that
-- the delivery report claims on its registry.
data LangPlan = LangPlan
  { langEnv :: [(Text, Text)]
  -- ^ Variables exported in every phase. A value is written into the shell
  -- command as it stands, so it may refer to @$PATH@; planners put only
  -- fixed text and checked names here.
  , langSources :: [Text]
  -- ^ The groups of approved hosts that phase 1 needs, besides the source
  -- host that every clone needs.
  , langFetch :: [Text]
  -- ^ Phase 1, in the cloned repository or the empty project, and through
  -- the proxy: the commands that download dependencies.
  , langPackages :: [Text]
  -- ^ Between the phases, offline and in a step of its own: the build of what
  -- phase 1 downloaded or of the project's own packages, when it can take much
  -- of the time that a step has. Phase 2 goes on from what it leaves, also when
  -- it failed.
  , langSetup :: [Text]
  -- ^ The start of phase 2, and of the step that builds the packages, offline:
  -- for example the install of what phase 1 downloaded.
  , langBuild :: Text
  -- ^ The project's own build, which a script of the repository may need to
  -- find done. Empty when the project has none, or when its tools build what
  -- they run by themselves.
  , langTest :: [Text]
  -- ^ The project's own build and test commands. Empty when the project
  -- has none that the review runs.
  , langCommand :: Text
  -- ^ The project's own command in the short form the review's comment
  -- shows, such as @cargo test@.
  , langMembers :: [Text]
  -- ^ The packages of the project's own workspace, by names that are safe in a
  -- command, when its tests can run without one of them.
  , langSkip :: Maybe Text
  -- ^ Why the review does not run this project at all, if it does not.
  }
  deriving stock (Eq, Show)

-- | A plan that does nothing, to be filled in field by field.
emptyPlan :: LangPlan
emptyPlan =
  LangPlan
    { langEnv = []
    , langSources = []
    , langFetch = []
    , langPackages = []
    , langSetup = []
    , langBuild = ""
    , langTest = []
    , langCommand = ""
    , langMembers = []
    , langSkip = Nothing
    }

-- | Join commands so that each runs only if the one before it succeeded.
chain :: [Text] -> Text
chain = T.intercalate " && " . filter (not . T.null)

-- | Run the build, print its exit code under the given name, and run the
-- tests, or a script, whatever the build did. A project's tests often read
-- what its build writes, and a failed build then shows in both.
-- "Dfreview.Sandbox.Output" reads the code.
buildThen :: Text -> Text -> Text -> Text
buildThen name build next = "{ " <> build <> "; " <> ownLine (name <> " exited") <> " $?; } && " <> next

-- | A script or a make target of the repository, after the project's build
-- when it has one, since a test, a check or a demo can read what the build
-- writes. The script alone decides the run, so its build has another name in
-- the log than the one of the repository's own run.
afterBuild :: LangPlan -> Text -> Text
afterBuild plan script
  | T.null (langBuild plan) = script
  | otherwise = buildThen buildBeforeScript (langBuild plan) script

-- | The @export@ command for a list of variables, or nothing for none.
exports :: [(Text, Text)] -> [Text]
exports = \case
  [] -> []
  variables -> ["export " <> T.unwords [name <> "=" <> value | (name, value) <- variables]]

-- | The command that writes a file of these lines.
writeLines :: Text -> [Text] -> Text
writeLines file rows = "printf '%s\\n' " <> T.unwords (map shellQuote rows) <> " > " <> file

-- | The command that puts @\/w\/shims@ first on the @PATH@: the folder of the
-- programs that a script may call by name and the image does not have.
shimsOnPath :: Text
shimsOnPath = "export PATH=/w/shims:$PATH"

-- | The commands that put programs into the folder of 'shimsOnPath', between
-- the one that makes that folder and the one that puts it on the @PATH@.
withShims :: [Text] -> [Text]
withShims make = ["mkdir -p /w/shims"] <> make <> [shimsOnPath]

-- | The command that prints a line of the review's own into the log of a
-- phase, for words that hold no single quote.
ownLine :: Text -> Text
ownLine said = "echo '[dfreview] " <> said <> "'"

-- | A line that the setup of phase 2 prints last. What follows it in the
-- log is the project's own output.
setupDone :: Text
setupDone = ownLine "setup done"

-- | Node 22, 24 or 26, the oldest of them that is no older than the version
-- asked for, or else 26, with the headers that native modules compile
-- against.
nodeToolchain :: Int -> [(Text, Text)]
nodeToolchain major =
  [("PATH", home <> "/bin:$PATH"), ("npm_config_nodedir", home)]
  where
    home
      | major > 24 = "/opt/toolchains/node26"
      | major > 22 = "/opt/toolchains/node24"
      | otherwise = "/opt/toolchains/node22"

-- | Go 1.25 or 1.26, whichever is closer to the version @go.mod@ names. Go
-- downloads a newer toolchain itself in phase 1 and finds it again offline.
-- Workspace mode is off, so the root module is the one that is tested.
goToolchain :: Int -> [(Text, Text)]
goToolchain minor =
  [("PATH", home <> "/bin:$PATH"), ("GOTOOLCHAIN", "auto"), ("GOWORK", "off")]
  where
    home = if minor >= 26 then "/opt/toolchains/go126" else "/opt/toolchains/go125"

-- | Python 3.12 or 3.13. A Python from Nix finds the native libraries of
-- downloaded wheels only through @LD_LIBRARY_PATH@.
pythonToolchain :: Int -> [(Text, Text)]
pythonToolchain minor =
  [("PATH", home <> "/bin:$PATH"), ("LD_LIBRARY_PATH", "$NIX_LD_LIBRARY_PATH")]
  where
    home = if minor >= 13 then "/opt/toolchains/python313" else "/opt/toolchains/python312"

-- | Rust through rustup, at the named toolchain. rustup ranks
-- @RUSTUP_TOOLCHAIN@ above any toolchain file in the repository, so the
-- repository cannot switch to another one. The toolchain is installed
-- under @\/w@, where phase 2 finds it again.
rustupToolchain :: Text -> [(Text, Text)]
rustupToolchain toolchain =
  [("PATH", "/opt/toolchains/rustup/bin:$PATH"), ("RUSTUP_HOME", "/w/rustup"), ("RUSTUP_TOOLCHAIN", toolchain)]

-- | One of the image's JDKs: 17, 21 or 25.
javaToolchain :: Int -> [(Text, Text)]
javaToolchain jdk =
  [("JAVA_HOME", home), ("PATH", home <> "/bin:$PATH")]
  where
    home = "/opt/toolchains/jdk" <> T.pack (show jdk)

-- | The top-level fields of a YAML file, none when it does not hold fields.
fieldsOf :: Text -> Object
fieldsOf yaml = case Yaml.decodeEither' (TE.encodeUtf8 yaml) of
  Right (Object fields) -> fields
  _ -> KeyMap.empty
