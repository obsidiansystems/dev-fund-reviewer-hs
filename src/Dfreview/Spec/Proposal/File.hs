-- | The pure rules about a PR's proposal files: which files count and how they
-- are ordered, and the value of a labelled field of an approved proposal.
module Dfreview.Spec.Proposal.File
  ( PullFile (..)
  , proposalFiles
  , CommitFile (..)
  , CommitFiles (..)
  , renamedTo
  , organizationLine
  , championLines
  ) where

import Data.Aeson (FromJSON (..), withObject, (.!=), (.:), (.:?))
import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (fields)
import Dfreview.Regex (matches, regexI)

-- | One file a PR changes.
data PullFile = PullFile
  { pullFilePath :: Text
  -- ^ The path in the repository.
  , pullFileStatus :: Text
  -- ^ GitHub's word for the change: @added@, @modified@, @renamed@, @removed@.
  }
  deriving stock (Eq, Show)

instance FromJSON PullFile where
  parseJSON = withObject "pull file" $ \o -> do
    path <- o .: "filename"
    status <- o .: "status"
    pure PullFile{pullFilePath = path, pullFileStatus = status}

-- | The proposal files a PR changes, in the order they are tried: files it adds,
-- then the first file under @proposals\/@, then renamed files, then modified ones.
proposalFiles :: [PullFile] -> [Text]
proposalFiles files =
  map (pullFilePath . snd) (sortOn rank (zip [0 :: Int ..] candidates))
  where
    candidates = filter keep files
    firstProposals =
      listToMaybe [i | (i, f) <- zip [0 :: Int ..] candidates, "proposals/" `T.isPrefixOf` pullFilePath f]
    keep f =
      matches (regexI "^(?:proposals|rfps)/.+\\.md$") (pullFilePath f)
        && pullFileStatus f /= "removed"
        && not (matches (regexI "(?:^|/)(?:_template|readme)\\.md$") (pullFilePath f))
    rank (i, f) = (priority, i)
      where
        priority
          | pullFileStatus f == "added" = 0 :: Int
          | Just i == firstProposals = 1
          | pullFileStatus f == "renamed" = 2
          | otherwise = 3

-- | One file a commit or a pull request changes, read only as far as a rename
-- matters: the path the file had before, when it was renamed there.
data CommitFile = CommitFile
  { commitFileName :: Text
  , commitFileStatus :: Text
  , commitFilePrevious :: Maybe Text
  }
  deriving stock (Eq, Show)

instance FromJSON CommitFile where
  parseJSON = withObject "commit file" $ \o -> do
    name <- o .: "filename"
    status <- o .: "status"
    previous <- o .:? "previous_filename"
    pure CommitFile{commitFileName = name, commitFileStatus = status, commitFilePrevious = previous}

-- | The files one commit changes. A commit that changes more files than GitHub
-- returns in one read has no list at all, which reads as no rename.
newtype CommitFiles = CommitFiles {commitFiles :: [CommitFile]}
  deriving stock (Eq, Show)

instance FromJSON CommitFiles where
  parseJSON = withObject "commit" $ \o -> CommitFiles <$> o .:? "files" .!= []

-- | Where a commit moved a path to, when it renamed it: the entry of the
-- commit's files that says it renamed the path we read. GitHub's word for a
-- rename is @renamed@, and only such an entry names a previous path.
renamedTo :: [CommitFile] -> Text -> Maybe Text
renamedTo files path =
  listToMaybe
    [ commitFileName file
    | file <- files
    , commitFilePrevious file == Just path
    , T.toLower (commitFileStatus file) == "renamed"
    ]

-- | The organization a proposal names, under one of 'organizationLabels'. The
-- first of them, when the proposal states the field more than once: the table
-- of fields comes first, and it is what the field means. Older proposals
-- have no such field and name the organization as their author.
organizationLine :: Text -> Maybe Text
organizationLine text = listToMaybe (fieldValues organizationLabels text <> fieldValues authorLabels text)

-- | The labels under which a proposal may name its organization.
organizationLabels :: [Text]
organizationLabels = ["Organization", "Organisation", "Org"]

-- | The labels under which a proposal names its author, or its authors.
authorLabels :: [Text]
authorLabels = ["Author", "Authors"]

-- | Every value of a labelled field, in document order. A proposal that states
-- a field twice, once in its table of fields and once in its prose, states it
-- twice: the first is what a field means, but a champion named only in the
-- other place is still a champion.
--
-- The field is a line @**Champion:** name@ or a two-cell table row, under any
-- of the given labels. A label is read without case or Markdown marks.
fieldValues :: [Text] -> Text -> [Text]
fieldValues labels text =
  [ value
  | (label, value) <- fields text
  , cleanLabel label `elem` wanted
  , not (T.null value)
  ]
  where
    wanted = map cleanLabel labels

-- | Every value naming a milestone's champions: the @Champion@ field, and any
-- field that names co-champions, such as @Co-Champions@ or the plural
-- @Champions@ of the pull request template. A co-champion who reviews a
-- delivery reviews it as a champion, so the gates are shown all of them: a
-- proposal that names them apart names one set of champions, and a co-champion
-- must not read as nobody.
--
-- The values are kept apart because each is read on its own. The champion
-- rules match one statement, for its @\@logins@ and then, when it has none,
-- for the name it starts with; of two names joined into one line, only the
-- first is read.
championLines :: Text -> [Text]
championLines = nubOrd . fieldValues championFields
  where
    championFields = ["Champion", "Champions", "Co-Champion", "Co-Champions"]

cleanLabel :: Text -> Text
cleanLabel =
  T.toLower
    . T.strip
    . T.dropWhileEnd (\c -> c == ':' || c == '*' || c == '_')
    . T.dropWhile (\c -> c == '*' || c == '_')
    . T.strip
