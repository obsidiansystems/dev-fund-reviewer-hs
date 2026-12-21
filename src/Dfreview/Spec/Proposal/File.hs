-- | The pure rules about a PR's proposal files: which files count and how they
-- are ordered, and the value of a labelled field of an approved proposal.
module Dfreview.Spec.Proposal.File
  ( PullFile (..)
  , proposalFiles
  , fieldValue
  , championLines
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:))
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

-- | The value of a labelled field of a proposal, such as @Champion@: a line
-- @**Champion:** name@ or a two-cell table row. The label is read without case
-- or Markdown marks.
fieldValue :: Text -> Text -> Maybe Text
fieldValue name text =
  listToMaybe
    [ T.strip value
    | (label, value) <- fields text
    , cleanLabel label == cleanLabel name
    , not (T.null (T.strip value))
    ]

-- | The lines naming a milestone's champions: the @Champion@ field, and any
-- field that names co-champions, such as @Co-Champions@ or the plural
-- @Champions@ of the pull request template. A co-champion who reviews a
-- delivery reviews it as a champion, so the gates are shown both lines: a
-- proposal that names them apart names one set of champions, and a co-champion
-- must not read as nobody. The values are joined into one line because the
-- champion rules read one line, for its @\@logins@ and then its name.
championLines :: Text -> Maybe Text
championLines text = case nubOrd named of
  [] -> Nothing
  values -> Just (T.intercalate ", " values)
  where
    named = [value | name <- championFields, Just value <- [fieldValue name text]]
    championFields = ["Champion", "Champions", "Co-Champion", "Co-Champions"]

cleanLabel :: Text -> Text
cleanLabel =
  T.toLower
    . T.strip
    . T.dropWhileEnd (\c -> c == ':' || c == '*' || c == '_')
    . T.dropWhile (\c -> c == '*' || c == '_')
    . T.strip
