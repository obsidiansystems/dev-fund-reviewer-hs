-- | A post on X. Its page shows nothing to a reader without scripts, but X
-- gives the post, with no login, to a site that wants to show it.
module Dfreview.Page.Post (postAddress, postPage) where

import Data.Aeson (FromJSON (..), decodeStrict', withObject, (.:))
import Data.Char (isAlphaNum)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Checks.Url (pathParts, stripWww)
import Dfreview.Http (Response (..))
import Network.URI (URI (..), URIAuth (..), parseURI)

-- | The address at which X gives a post, from the address of the post's page;
-- 'Nothing' for any other page. All that it takes from the page's address is
-- the name of the account and the ID of the post.
postAddress :: Text -> Maybe Text
postAddress url = do
  address <- parseURI (T.unpack url)
  host <- uriRegName <$> uriAuthority address
  case pathParts (T.pack (uriPath address)) of
    account : "status" : post : _
      | stripWww (T.pack host) `elem` postHosts
      , T.all isNameChar (account <> post) ->
          Just ("https://publish.x.com/oembed?omit_script=1&url=https://x.com/" <> account <> "/status/" <> post)
    _ -> Nothing
  where
    isNameChar c = isAlphaNum c || c == '_'

-- | The hosts of X's pages, without a leading @www.@.
postHosts :: [Text]
postHosts = ["x.com", "mobile.x.com", "twitter.com", "mobile.twitter.com"]

-- | The page of a post, given its address and what X answered when asked for
-- the post: its words, its author and its day, or that X gave no post, be it
-- gone or only not given to other sites. 'Nothing' when the answer says
-- neither, as for a post that only some may see.
postPage :: Text -> Response -> Maybe (Either Text Response)
postPage url answer = case responseStatus answer of
  200 -> Right . page <$> decodeStrict' (responseBody answer)
  404 -> Just (Left "X gave no post for this address (404)")
  _ -> Nothing
  where
    page post =
      answer
        { responseUrl = url
        , responseBody = TE.encodeUtf8 (postHtml post)
        , responseContentType = "text/html; charset=utf-8"
        }

-- | What X tells of a post.
newtype Post = Post
  { postHtml :: Text
  -- ^ Its words, its author and its day, as HTML.
  }

instance FromJSON Post where
  parseJSON = withObject "Post" $ \o -> Post <$> o .: "html"
