-- | The branches and tags of a repository, by their names, and the branch that
-- the links of a report name.
module Dfreview.Checks.Refs
  ( refNames
  , linkedBranch
  , mostNamed
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Containers.ListUtils (nubOrd)
import Data.List (isPrefixOf, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (LinkKind (..), classifyLink, linksInto, pathParts)
import Dfreview.GitHub (GhError, GitHub, ghGet, logUnread)
import Dfreview.Http (escapedPart)

-- | The names of a repository's branches and tags that start with a text.
refNames :: GitHub -> Text -> Text -> IO (Either GhError [Text])
refNames gh repo start = fmap concat . sequence <$> mapM (namesOf gh repo) [BranchesFrom start, TagsFrom start]

-- | The branches or the tags whose names start with a text.
data RefsFrom = BranchesFrom Text | TagsFrom Text

-- | The names of these branches or tags of a repository.
namesOf :: GitHub -> Text -> RefsFrom -> IO (Either GhError [Text])
namesOf gh repo refs =
  fmap (mapMaybe (T.stripPrefix ("refs/" <> space <> "/") . refAnswerName))
    <$> ghGet gh ("repos/" <> repo <> "/git/matching-refs/" <> space <> "/" <> escapedPart start)
  where
    -- GitHub's word for the kind, and the text
    (space, start) = case refs of
      BranchesFrom text -> ("heads", text)
      TagsFrom text -> ("tags", text)

-- | A ref as GitHub lists it, by its whole name, such as @refs/heads/main@.
newtype RefAnswer = RefAnswer {refAnswerName :: Text}

instance FromJSON RefAnswer where
  parseJSON = withObject "ref" $ \o -> RefAnswer <$> o .: "ref"

-- | The branch that these links into the files and folders of a repository
-- name ('mostNamed'). A link at a commit or a tag names none. When GitHub's
-- list of the branches could not be read, the log says so.
linkedBranch :: GitHub -> Text -> [Text] -> IO (Maybe Text)
linkedBranch gh repo urls = do
  -- the name of one branch can start with that of another, such as m10 with m1, and then stands in both answers
  branches <- nubOrd . concat <$> mapM startingWith (nubOrd (mapMaybe listToMaybe linked))
  pure (mostNamed [branch | parts <- linked, branch <- branches, pathParts branch `isPrefixOf` parts])
  where
    -- the parts of each address after @blob@ or @tree@: a branch's name can take several
    linked = [ref : pathParts path | Just (ref, path) <- map (refAndPath . classifyLink) (linksInto repo urls)]
    refAndPath = \case
      LinkBlob _ ref path -> Just (ref, path)
      LinkTree _ ref path -> Just (ref, path)
      _ -> Nothing
    startingWith start = namesOf gh repo (BranchesFrom start) >>= either (([] <$) . unread start) pure
    unread start = logUnread ("the branches of " <> repo <> " that start with " <> start) "none of them is taken for the delivered one"

-- | The name that stands most often in a list, and the first of those that
-- stand as often.
mostNamed :: [Text] -> Maybe Text
mostNamed names = listToMaybe (sortOn (Down . times) (nubOrd names))
  where
    times name = length (filter (== name) names)
