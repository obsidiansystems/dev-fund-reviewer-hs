-- | What the model is told of the settings that the delivered tests and
-- examples read from the environment. A test that finds none can end without
-- its work and still pass, so a run on LocalNet shows little unless the model
-- gives it the settings. Code sees that a file reads a name, and not what the
-- file does without one, so the model is told no more than that.
module Dfreview.Agent.RunSettings (deliveredSettings) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Tools.Common (block)
import Dfreview.Checks.Names (settingsRead)
import Dfreview.Checks.Paths (examplePath, isCodePath, programFile, testPath)
import Dfreview.Regex (matches)
import Dfreview.Sandbox.Templates (maxVariables)
import Dfreview.Text (cut, more, plural, upTo)
import Dfreview.Verify.Sources (Sources (..))

-- | The files of tests and of examples in these delivered repositories that
-- read settings, and how to ask for a run of one; 'Nothing' when there is
-- none. A repository that was not read is passed over.
deliveredSettings :: Sources -> [Text] -> IO (Maybe Text)
deliveredSettings sources repos = withRows heading advice . concat <$> mapM (settingRows sources (filter testOrExample)) repos
  where
    heading = "Files of tests and of examples that read settings from the environment, each with the names that code found in it:"
    advice =
      "Code finds the names by patterns, so it can miss one, and it does not look for those of a shell script. \
      \The review's own runs without LocalNet set none of \
      \these settings. When an item needs such a test or example, ask for it with request_run, with localnet true \
      \and in env each of its settings that LocalNet has a variable for. Leave out the others."
    testOrExample path = any (`matches` T.pack path) [testPath, examplePath]

-- | These rows between a heading and what to do about them, in a data block
-- since they hold the delivery's own words, or 'Nothing' when there are no
-- rows.
withRows :: Text -> Text -> [Text] -> Maybe Text
withRows heading advice rows
  | null rows = Nothing
  | otherwise = Just (T.intercalate "\n" [heading, block "code" (T.intercalate "\n" rows), advice])

-- | A row of at most 1,000 characters for each file picked from those of a
-- repository that is a program and reads a setting: the first 20 files, each
-- with as many of its settings as one run can set, and the rest counted. Each
-- file is read once.
settingRows :: Sources -> ([FilePath] -> [FilePath]) -> Text -> IO [Text]
settingRows sources pick repo = do
  texts <- mapM (sourceFile sources repo) programs
  let rows =
        [ cut 1000 (T.pack path <> ofRepo <> ": " <> upTo maxVariables more names)
        | (path, Right text) <- zip programs texts
        , names@(_ : _) <- [settingsRead text]
        ]
      (first, others) = splitAt 20 rows
  pure (first <> [plural (length others) "more file" <> ofRepo | not (null others)])
  where
    programs = [path | path <- foldMap pick (sourceFiles sources repo), isCodePath path, matches programFile (T.pack path)]
    ofRepo = " of " <> repo
