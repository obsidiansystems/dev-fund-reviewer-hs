-- | What the model is told of the settings that the delivered tests and
-- examples read from the environment: those that code finds, before it asks
-- for a run, and in the answer those that the run leaves unset. A test that
-- finds none can end without its work and still pass, so a run on LocalNet
-- shows little unless the model gives it the settings. Code sees that a file
-- reads a name, and not what the file does without one, so the model is told
-- no more than that.
module Dfreview.Agent.RunSettings (deliveredSettings, unsetSettings, namedFiles) where

import Data.List (isSuffixOf)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Tools.Common (block)
import Dfreview.Checks.Names (settingsRead)
import Dfreview.Checks.Paths (examplePath, isCodePath, programFile, testPath)
import Dfreview.Regex (matches)
import Dfreview.Sandbox.Localnet.Provision (localnetVariables)
import Dfreview.Sandbox.Project (holds)
import Dfreview.Sandbox.Templates (maxVariables)
import Dfreview.Text (cut, more, plural, upTo)
import Dfreview.Types.Sandbox (QueuedRun (..), RunTemplate (..))
import Dfreview.Verify.Sources (Sources (..))
import System.FilePath (dropTrailingPathSeparator, normalise, splitDirectories, splitFileName, takeDirectory)

-- | The files of tests and of examples in these delivered repositories that
-- read settings, and how to ask for a run of one; 'Nothing' when there is
-- none. A repository that was not read is passed over.
deliveredSettings :: Sources -> [Text] -> IO (Maybe Text)
deliveredSettings sources repos = withRows heading advice . concat <$> mapM (settingRows sources [] (filter testOrExample)) repos
  where
    heading = "Files of tests and of examples that read settings from the environment, each with the names that code found in it:"
    advice =
      "Code finds the names by patterns, so it can miss one, and it does not look for those of a shell script. \
      \The review's own runs without LocalNet set none of \
      \these settings. When an item needs such a test or example, ask for it with request_run, with localnet true \
      \and in env each of its settings that LocalNet has a variable for. Leave out the others."
    testOrExample path = any (`matches` T.pack path) [testPath, examplePath]

-- | The settings that a run on LocalNet leaves unset, of those that the files
-- it names read ('namedFiles'), and how to give them; 'Nothing' when there is
-- none, and for a run that is not on LocalNet, which can set none.
unsetSettings :: Sources -> QueuedRun -> IO (Maybe Text)
unsetSettings sources run@QueuedRun{queuedRepo = repo, queuedLocalnet = localnet, queuedEnv = env}
  | localnet = withRows heading advice <$> settingRows sources given (namedFiles run) repo
  | otherwise = pure Nothing
  where
    given = map fst env <> localnetVariables
    heading = "The files that this run names read these settings, which it leaves unset:"
    advice =
      "When LocalNet has a variable for one of them, ask for the same run again with all its pairs in env, also \
      \those you gave: it takes the place of this one and does not count as another. Leave out a setting that \
      \LocalNet has no variable for."

-- | These rows between a heading and what to do about them, in a data block
-- since they hold the delivery's own words, or 'Nothing' when there are no
-- rows.
withRows :: Text -> Text -> [Text] -> Maybe Text
withRows heading advice rows
  | null rows = Nothing
  | otherwise = Just (T.intercalate "\n" [heading, block "code" (T.intercalate "\n" rows), advice])

-- | A row of at most 1,000 characters for each file picked from those of a
-- repository that is a program and reads a setting beside the given ones: the
-- first 20 files, each with as many of its settings as one run can set, and
-- the rest counted. Each file is read once.
settingRows :: Sources -> [Text] -> ([FilePath] -> [FilePath]) -> Text -> IO [Text]
settingRows sources given pick repo = do
  texts <- mapM (sourceFile sources repo) programs
  let rows =
        [ cut 1000 (T.pack path <> ofRepo <> ": " <> upTo maxVariables more names)
        | (path, Right text) <- zip programs texts
        , names@(_ : _) <- [filter (`notElem` given) (settingsRead text)]
        ]
      (first, others) = splitAt 20 rows
  pure (first <> [plural (length others) "more file" <> ofRepo | not (null others)])
  where
    programs = [path | path <- foldMap pick (sourceFiles sources repo), isCodePath path, matches programFile (T.pack path)]
    ofRepo = " of " <> repo

-- | The files of its repository that a run's arguments name: a test, an
-- example or a binary of a crate, the file or the folder of pytest, and the
-- folders of go test. None for any other run, such as that of a whole
-- package, a script or a target of a Makefile, and none for the binary that
-- has its package's name, src/main.rs.
namedFiles :: QueuedRun -> [FilePath] -> [FilePath]
namedFiles QueuedRun{queuedTemplate = template, queuedArgs = args} files = case template of
  CargoTest -> ofTargets
  CargoRun -> ofTargets
  GoTest -> within covers
  Pytest -> within holds
  _ -> []
  where
    ofTargets = cargoFiles args files
    within holding = filter (\file -> any (`holding` file) places) files
    -- go test runs the files right in a folder, and with /... after it those
    -- of the folders below it as well
    covers place file = case splitFileName place of
      (folder, "...") -> folder `holds` file
      _ -> takeDirectory file == place
    -- a file or a folder, without the name of a test that pytest takes after it
    places = map (dropTrailingPathSeparator . normalise . T.unpack . T.takeWhile (/= ':')) args

-- | The files of the targets that the flags of a cargo command name. When
-- several crates have a target of one name, the folder that is named as the
-- package asked for tells which is meant. With none asked for, all of them
-- count, and with one that no folder is named as, none of them does.
cargoFiles :: [Text] -> [FilePath] -> [FilePath]
cargoFiles args files =
  [ file
  | (flag, name) <- flags
  , Just folder <- [lookup flag targetFolders]
  , file <- inPackage (filter (isTarget folder (T.unpack name)) files)
  ]
  where
    -- each argument with the next, and so each flag with its value
    flags = zip args (drop 1 args)
    packages = [T.unpack package | (flag, package) <- flags, flag == "-p" || flag == "--package"]
    -- the target's own file, or the main file in a folder with its name
    isTarget folder name file = any (`isSuffixOf` splitDirectories file) [folder <> [name <> ".rs"], folder <> [name, "main.rs"]]
    -- those in a folder named as a package asked for, where there is a choice
    inPackage found
      | null packages || length found < 2 = found
      | otherwise = filter (any (`elem` packages) . splitDirectories) found

-- | The folder of a crate where Cargo looks for the target that a flag names.
targetFolders :: [(Text, [FilePath])]
targetFolders = [("--test", ["tests"]), ("--example", ["examples"]), ("--bin", ["src", "bin"])]
