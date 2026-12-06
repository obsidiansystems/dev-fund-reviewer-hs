-- | The pure rules about a PR's proposal files: which files count and how they
-- are ordered, and the value of a labelled field of an approved proposal.
module Dfreview.Spec.Proposal.File
  ( PullFile (..)
  , proposalFiles
  , fieldValue
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:))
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
    rank (i, f) =
      ( if pullFileStatus f == "added"
          then 0 :: Int
          else
            if Just i == firstProposals
              then 1
              else
                if pullFileStatus f == "renamed"
                  then 2
                  else 3
      , i
      )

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

cleanLabel :: Text -> Text
cleanLabel =
  T.toLower
    . T.strip
    . T.dropWhileEnd (\c -> c == ':' || c == '*' || c == '_')
    . T.dropWhile (\c -> c == '*' || c == '_')
    . T.strip
