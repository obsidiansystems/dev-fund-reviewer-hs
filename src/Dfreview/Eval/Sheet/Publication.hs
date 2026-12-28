-- | Where the grader published step 1's sha256 before the reveal: a
-- comment on GitHub, which anyone can open to see that step 1 was
-- recorded before the bot's lines were shown and has not changed since
-- (eval/METHOD.md section 7).
module Dfreview.Eval.Sheet.Publication
  ( Publication (..)
  , commentPath
  , publicationOf
  , holdsHash
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), genericParseJSON, genericToJSON)
import Data.Char (isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.Checks.Url (LinkKind (..), classifyLink)
import Dfreview.Eval.Sheet (Step1 (..), step1Hash)
import Dfreview.GitHub (Comment (..), issueCommentPath)
import Dfreview.Json (recordOptions)
import Dfreview.Text (showText)
import GHC.Generics (Generic)

-- | The comment that held step 1's sha256, and the later of the times
-- GitHub gives for its posting and its last edit: the hash was public by
-- then.
data Publication = Publication
  { publicationUrl :: Text
  , publicationAt :: UTCTime
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Publication where toJSON = genericToJSON (recordOptions "publication")
instance FromJSON Publication where parseJSON = genericParseJSON (recordOptions "publication")

-- | The API path of the address of a comment on GitHub, on an issue or a
-- pull request; 'Nothing' for any other address.
commentPath :: Text -> Maybe Text
commentPath url = case classifyLink url of
  LinkIssueComment repo ident -> Just (issueCommentPath repo ident)
  _ -> Nothing

-- | Where and when step 1's sha256 was published, from the comment at the
-- address the grader gave, as GitHub gives it. It refuses a comment that
-- GitHub gives at another address, and one that does not hold the hash.
publicationOf :: Step1 -> Text -> Comment -> Either Text Publication
publicationOf s1 url comment
  | commentUrl comment /= url =
      Left ("GitHub gives the comment at " <> commentUrl comment <> ", not at " <> url <> ": give the comment's own address")
  | not (holdsHash hash (commentBody comment)) =
      Left ("the comment " <> url <> " does not hold " <> hash <> ", the sha256 of step 1 of " <> showText (step1Issue s1) <> ": post it there first")
  | otherwise = Right Publication{publicationUrl = url, publicationAt = max (commentCreatedAt comment) (commentUpdatedAt comment)}
  where
    hash = step1Hash s1

-- | Whether a text holds the hash as a whole run of hex digits, in either
-- case: not as a part of a longer one.
holdsHash :: Text -> Text -> Bool
holdsHash hash = elem hash . T.split (not . isHexDigit) . T.toLower
