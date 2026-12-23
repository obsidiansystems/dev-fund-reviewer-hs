-- | "Dfreview.Gates.Board": why the board could not be read, from answers in
-- the form GitHub gives them. The first is GitHub's own, to a token without
-- the scope.
module Dfreview.Gates.BoardSpec (spec) where

import Data.Aeson (Value)
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Dfreview.Gates.Board (whyUnread)
import Dfreview.GitHub (GhError, GraphqlAnswer (..), readAnswer)
import Test.Hspec

spec :: Spec
spec = describe "whyUnread" $ do
  it "says that a token without the scope cannot read the board" $
    reason 200 "{\"errors\": [{\"type\": \"INSUFFICIENT_SCOPES\", \"locations\": [{\"line\": 1, \"column\": 52}], \"message\": \"Your token has not been granted the required scopes to execute this query. The 'projectV2' field requires one of the following scopes: ['read:project'], but your token has only been granted the: ['repo'] scopes. Please modify your token's scopes at: https://github.com/settings/tokens.\"}]}"
      `shouldBe` Just "the token cannot read the board (no Projects read access)"

  it "says the same of an App without the permission" $
    reason 200 "{\"data\": {\"organization\": {\"projectV2\": null}}, \"errors\": [{\"type\": \"FORBIDDEN\", \"path\": [\"organization\", \"projectV2\"], \"message\": \"Resource not accessible by integration\"}]}"
      `shouldBe` Just "the token cannot read the board (no Projects read access)"

  it "gives GitHub's words for a GraphQL error of another type" $
    reason 200 "{\"data\": {\"organization\": {\"projectV2\": null}}, \"errors\": [{\"type\": \"NOT_FOUND\", \"path\": [\"organization\", \"projectV2\"], \"message\": \"Could not resolve to a ProjectV2 with the number 5.\"}]}"
      `shouldBe` Just "the read from GitHub failed: GraphQL: NOT_FOUND: Could not resolve to a ProjectV2 with the number 5"

  it "gives GitHub's words for a refused request" $
    reason 401 "{\"message\": \"Bad credentials\", \"documentation_url\": \"https://docs.github.com/rest\", \"status\": \"401\"}"
      `shouldBe` Just "GitHub answered 401: Bad credentials"

-- | Why the board could not be read, from the status and body of the answer
-- to its query; 'Nothing' for an answer without an error.
reason :: Int -> ByteString -> Maybe Text
reason code body = either (Just . whyUnread) (const Nothing) (readAnswer code body >>= graphqlAnswer :: Either GhError Value)
