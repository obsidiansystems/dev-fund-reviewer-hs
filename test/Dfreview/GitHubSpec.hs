-- | "Dfreview.GitHub": which requests are sent again, and what an answer
-- gives: its value, or the words for its error. The loop that sends a
-- request again is scripted here: each try gets the next answer of the
-- script, and is sent at once, with no wait and no network.
module Dfreview.GitHubSpec (spec) where

import Control.Exception (AsyncException (..), SomeException, throwIO, toException)
import Control.Monad (forM_)
import Data.Aeson (Value (..), decode, encode, object, toJSON, (.=))
import Data.Bifunctor (first)
import Data.ByteString.Lazy (ByteString)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.GitHub (ComparisonStatus (..), GhError, GitHub (..), GraphqlAnswer (..), TreeAnswer (..), comparisonPath, comparisonStatusPath, describeError, getTree, ghGet, ghGetUntil, graphqlWaits, issueCommentPath, issuePath, pullPath, readAnswer, retryStatuses, retrying, statusIn)
import Dfreview.StandIn (Call (..), answeringPages, asking)
import Network.HTTP.Client qualified as Client
import Test.Hspec

spec :: Spec
spec = do
  describe "statusIn" $
    it "gives the status of an answer that is one of these, and nothing for another" $
      map (statusIn retryStatuses) [502, 503, 504, 200, 403, 429, 500] `shouldBe` [Just 502, Just 503, Just 504, Nothing, Nothing, Nothing, Nothing]

  describe "retrying" $ do
    it "sends a read again after an answer of 502, and gives the answer that came" $ do
      (send, sent) <- scripted [pure 502, pure 200]
      resending atOnce id send `shouldReturn` 200
      sent `shouldReturn` 2

    it "sends a read again after an answer of 503 or 504 and after a failed connection" $ do
      (send, sent) <- scripted [pure 503, pure 504, unreached, pure 200]
      resending atOnce id send `shouldReturn` 200
      sent `shouldReturn` 4

    it "reports each time why it sends a read again, and after how many seconds" $ do
      reports <- newIORef []
      (send, _) <- scripted [pure 502, unreached, cutOff, pure 200]
      retrying (\line -> modifyIORef' reports (<> [line])) atOnce (statusIn retryStatuses) send `shouldReturn` 200
      readIORef reports
        `shouldReturn` [ "GitHub answered 502; sent again in 0 seconds"
                       , "ConnectionFailure user error (connection refused); sent again in 0 seconds"
                       , "user error (connection reset by peer); sent again in 0 seconds"
                       ]

    it "gives the fifth try's answer or failure, as one try would, when every try answers 502 or cannot connect" $ do
      (badGateway, sentBadGateway) <- scripted (repeat (pure 502))
      resending atOnce id badGateway `shouldReturn` 502
      sentBadGateway `shouldReturn` 5
      (failing, sentFailing) <- scripted (repeat unreached)
      resending atOnce id failing `shouldThrow` anyException
      sentFailing `shouldReturn` 5

    it "does not send a read again after an answer of 403, 404, 429 or 500" $
      forM_ [403, 404, 429, 500] $ \code -> do
        (send, sent) <- scripted [pure code, pure 200]
        resending atOnce id send `shouldReturn` code
        sent `shouldReturn` 1

    it "sends a read again after each way the HTTP client reports a connection that was not made or broke" $
      forM_ [Client.ConnectionTimeout, Client.ConnectionFailure connectionRefused, Client.InternalException connectionRefused, Client.ConnectionClosed, Client.NoResponseDataReceived, Client.IncompleteHeaders, Client.ResponseBodyTooShort 2 1, Client.InvalidChunkHeaders] $ \why -> do
        (send, sent) <- scripted [failed why, pure 200]
        resending atOnce id send `shouldReturn` 200
        sent `shouldReturn` 2

    it "sends a read again after the socket failed while the answer's body was read" $ do
      (send, sent) <- scripted [cutOff, pure 200]
      resending atOnce id send `shouldReturn` 200
      sent `shouldReturn` 2

    it "does not send a read again after a failure of the HTTP client that is not one of the connection" $
      forM_ [Client.TlsNotSupported, Client.InvalidDestinationHost "", Client.InvalidStatusLine "not HTTP", Client.TooManyRedirects []] $ \why -> do
        (send, sent) <- scripted [failed why, pure 200]
        resending atOnce id send `shouldThrow` anyException
        sent `shouldReturn` 1

    it "does not send a read again whose thread was stopped" $ do
      (send, sent) <- scripted [throwIO ThreadKilled, pure 200]
      resending atOnce id send `shouldThrow` (== ThreadKilled)
      sent `shouldReturn` 1

    it "does not send a read again that timed out" $ do
      (send, sent) <- scripted [timedOut, pure 200]
      resending atOnce id send `shouldThrow` anyException
      sent `shouldReturn` 1

    it "does not send a read again whose address the HTTP client could not read" $ do
      (send, sent) <- scripted [badAddress, pure 200]
      resending atOnce id send `shouldThrow` anyException
      sent `shouldReturn` 1

    it "sends a POST once, since it is given no waits: GitHub may have carried out a try whose answer failed" $ do
      (send, sent) <- scripted [pure 502, pure 201]
      resending [] id send `shouldReturn` 502
      sent `shouldReturn` 1

  describe "graphqlWaits" $ do
    it "sends a query again after 2, 4, 8 and 16 seconds, and a mutation once" $ do
      graphqlWaits "query { viewer { login } }" `shouldBe` [2, 4, 8, 16]
      graphqlWaits "mutation { updateProjectV2ItemFieldValue }" `shouldBe` []

    it "sends a query in its shorthand form or after white space again, and a mutation after white space once" $ do
      graphqlWaits "\n  query { viewer { login } }" `shouldBe` [2, 4, 8, 16]
      graphqlWaits "{ viewer { login } }" `shouldBe` [2, 4, 8, 16]
      graphqlWaits "\n  { viewer { login } }" `shouldBe` [2, 4, 8, 16]
      graphqlWaits "\n  mutation { updateProjectV2ItemFieldValue }" `shouldBe` []

  describe "ghGet" $
    it "says of a read that could not be made the reason alone, not the request" $ do
      -- this client has no TLS, so the read fails before anything is sent
      manager <- Client.newManager Client.defaultManagerSettings
      answer <- ghGet GitHub{gitHubManager = manager, gitHubToken = Nothing} "repos/acme/widget"
      wordsOf answer `shouldBe` Just "the read from GitHub failed: TlsNotSupported"

  describe "ghGetUntil" $
    it "reads a list from page to page, up to the one that holds what is needed, the last one or the most pages it may read, and gives the error of a page that cannot be read" $ do
      let pages =
            [ ("/numbers", (toJSON [1 :: Int, 2], Just "/numbers?after=a"))
            , ("/numbers?after=a", (toJSON [3 :: Int, 4], Just "/numbers?after=b"))
            , ("/numbers?after=b", (toJSON [5 :: Int], Nothing))
            , ("/broken", (toJSON [1 :: Int], Just "/lost"))
            ]
          reading most needed path = do
            (gh, calls) <- answeringPages (\call -> fromMaybe (Null, Nothing) (lookup (callPath call) pages))
            numbers <- ghGetUntil gh most (elem needed) path :: IO (Either GhError [Int])
            asked <- length <$> calls
            pure (either (const Nothing) Just numbers, asked)
      reading 5 3 "numbers" `shouldReturn` (Just [1, 2, 3, 4], 2)
      reading 5 9 "numbers" `shouldReturn` (Just [1, 2, 3, 4, 5], 3)
      reading 2 9 "numbers" `shouldReturn` (Just [1, 2, 3, 4], 2)
      reading 5 9 "broken" `shouldReturn` (Nothing, 2)

  describe "readAnswer" $ do
    it "names a refused request by its status and GitHub's message" $
      wordsOf (readAnswer 403 "{\"message\": \"Resource not accessible by integration\", \"documentation_url\": \"https://docs.github.com/rest\", \"status\": \"403\"}")
        `shouldBe` Just "GitHub answered 403: Resource not accessible by integration"

    it "gives GitHub's message without the full stop at its end, since the sentence that quotes it has its own" $
      wordsOf (readAnswer 403 "{\"message\": \"You have exceeded a secondary rate limit. Please wait a few minutes before you try again.\"}")
        `shouldBe` Just "GitHub answered 403: You have exceeded a secondary rate limit. Please wait a few minutes before you try again"

    it "adds the messages of the errors below GitHub's message, which say why a write was refused" $
      wordsOf (readAnswer 422 "{\"message\": \"Validation Failed\", \"errors\": [{\"resource\": \"IssueComment\", \"code\": \"unprocessable\", \"field\": \"data\", \"message\": \"Body is too long (maximum is 65536 characters)\"}]}")
        `shouldBe` Just "GitHub answered 422: Validation Failed: Body is too long (maximum is 65536 characters)"

    it "gives GitHub's message alone when the error below it has none" $
      wordsOf (readAnswer 422 "{\"message\": \"Validation Failed\", \"errors\": [{\"resource\": \"Label\", \"code\": \"already_exists\", \"field\": \"name\"}]}")
        `shouldBe` Just "GitHub answered 422: Validation Failed"

    it "keeps the message of one error below GitHub's message when another has none" $
      wordsOf (readAnswer 422 "{\"message\": \"Validation Failed\", \"errors\": [{\"resource\": \"IssueComment\", \"code\": \"missing_field\", \"field\": \"body\"}, {\"resource\": \"IssueComment\", \"code\": \"unprocessable\", \"field\": \"data\", \"message\": \"Body is too long (maximum is 65536 characters)\"}]}")
        `shouldBe` Just "GitHub answered 422: Validation Failed: Body is too long (maximum is 65536 characters)"

    it "names an answer without a message, such as the page of a gateway, by its status alone" $
      forM_ ["<html><body><h1>502 Bad Gateway</h1></body></html>", "{}", ""] $ \body ->
        wordsOf (readAnswer 502 body) `shouldBe` Just "GitHub answered 502"

    it "cuts GitHub's words at 200 characters" $
      wordsOf (readAnswer 403 (encode (object ["message" .= T.replicate 201 "a"])))
        `shouldBe` Just ("GitHub answered 403: " <> T.replicate 200 "a")

    it "says of a 404 or a 410 that GitHub does not have it or does not show it, whatever its message" $
      forM_ [404, 410] $ \code ->
        wordsOf (readAnswer code "{\"message\": \"Not Found\"}") `shouldBe` Just "GitHub does not have it, or does not show it to the bot"

    it "gives null for a success without a body" $
      readAnswer 204 "" `shouldBe` Right Null

    it "says that the read failed when a success is not JSON" $
      wordsOf (readAnswer 200 "<html></html>") `shouldSatisfy` maybe False (T.isPrefixOf "the read from GitHub failed: ")

  describe "GraphqlAnswer" $ do
    it "names each error of a GraphQL answer by its type, if it has one, and its message" $
      wordsOf (graphqlOf "{\"data\": null, \"errors\": [{\"type\": \"NOT_FOUND\", \"message\": \"Could not resolve to an Organization with the login of 'acme'.\"}, {\"message\": \"Something went wrong\"}]}")
        `shouldBe` Just "the read from GitHub failed: GraphQL: NOT_FOUND: Could not resolve to an Organization with the login of 'acme'; Something went wrong"

    it "cuts the errors' words at 300 characters, and keeps the type, which stands first" $
      wordsOf (graphqlOf (encode (object ["errors" .= [object ["type" .= ("NOT_FOUND" :: Text), "message" .= T.replicate 300 "a"]]])))
        `shouldBe` Just ("the read from GitHub failed: GraphQL: NOT_FOUND: " <> T.replicate 289 "a")

    it "gives the data of an answer without errors, whether their list is left out or empty" $
      forM_ ["{\"data\": {\"organization\": null}}", "{\"data\": {\"organization\": null}, \"errors\": []}"] $ \body ->
        graphqlOf body `shouldBe` Right (object ["organization" .= Null])

  describe "ComparisonStatus" $
    it "reads the four words of GitHub's comparison, and no other" $
      map decode ["\"ahead\"", "\"behind\"", "\"identical\"", "\"diverged\"", "\"unrelated\""]
        `shouldBe` [Just Ahead, Just Behind, Just Identical, Just Diverged, Nothing]

  describe "getTree" $
    it "asks for every path of a commit, and gives an error for a list that GitHub cut short" $ do
      let listing cutShort _ = (200, object ["truncated" .= cutShort, "tree" .= [object ["path" .= ("api/go.mod" :: Text)]]])
          tree cutShort = asking (listing cutShort) (\gh -> first describeError <$> getTree gh "acme/sdk" "0123abc")
      tree False `shouldReturn` (Right (TreeAnswer ["api/go.mod"]), ["/repos/acme/sdk/git/trees/0123abc?recursive=1"])
      (answer, _) <- tree True
      answer `shouldSatisfy` either (T.isInfixOf "GitHub cut the list short") (const False)

  describe "issueCommentPath" $
    it "gives GitHub's path for a comment from its repository and its id, without the number of its issue" $
      map (uncurry issueCommentPath) [("acme/sdk", 42), ("acme/cli", 7)]
        `shouldBe` ["repos/acme/sdk/issues/comments/42", "repos/acme/cli/issues/comments/7"]

  describe "issuePath" $
    it "gives GitHub's path for an issue from its repository and its number" $
      map (uncurry issuePath) [("acme/sdk", 42), ("acme/cli", 7)]
        `shouldBe` ["repos/acme/sdk/issues/42", "repos/acme/cli/issues/7"]

  describe "pullPath" $
    it "gives GitHub's path for a pull request from its repository and its number" $
      map (uncurry pullPath) [("acme/sdk", 42), ("acme/cli", 7)]
        `shouldBe` ["repos/acme/sdk/pulls/42", "repos/acme/cli/pulls/7"]

  describe "comparisonPath" $
    it "gives GitHub's path for a comparison from its repository and its two versions" $
      comparisonPath "acme/sdk" "v1.0.0...v1.1.0" `shouldBe` "repos/acme/sdk/compare/v1.0.0...v1.1.0"

  describe "comparisonStatusPath" $
    it "asks for the page of a comparison that lists no file" $
      comparisonStatusPath "acme/sdk" "v1.0.0" "main" `shouldBe` "repos/acme/sdk/compare/v1.0.0...main?per_page=1&page=2"

-- | The words for the error an answer gives, 'Nothing' when it gives none.
wordsOf :: Either GhError Value -> Maybe Text
wordsOf = either (Just . describeError) (const Nothing)

-- | What a GraphQL answer with this body gives: its data, or the error.
graphqlOf :: ByteString -> Either GhError Value
graphqlOf body = readAnswer 200 body >>= graphqlAnswer

-- | A request whose tries get these answers in turn, and the number of
-- times it was sent.
scripted :: [IO answer] -> IO (IO answer, IO Int)
scripted answers = do
  left <- newIORef answers
  sent <- newIORef (0 :: Int)
  let send = do
        modifyIORef' sent (+ 1)
        next <- readIORef left
        case next of
          [] -> fail "the script has no more answers"
          page : rest -> writeIORef left rest >> page
  pure (send, readIORef sent)

-- | 'retrying' as for a read of GitHub, whose reports nobody reads.
resending :: [Int] -> (answer -> Int) -> IO answer -> IO answer
resending waits status = retrying (const (pure ())) waits (statusIn retryStatuses . status)

-- | The waits of a read's four new tries, each sent at once.
atOnce :: [Int]
atOnce = [0, 0, 0, 0]

-- | A try that failed in the HTTP client for this reason.
failed :: Client.HttpExceptionContent -> IO answer
failed = throwIO . Client.HttpExceptionRequest Client.defaultRequest

-- | What the socket says when nothing listens at the address.
connectionRefused :: SomeException
connectionRefused = toException (userError "connection refused")

-- | A try that got no answer because the connection failed.
unreached :: IO answer
unreached = failed (Client.ConnectionFailure connectionRefused)

-- | A try whose socket failed while the answer's body was read.
cutOff :: IO answer
cutOff = throwIO (userError "connection reset by peer")

-- | A try that got no answer within its time limit.
timedOut :: IO answer
timedOut = failed Client.ResponseTimeout

-- | A try whose address the HTTP client could not read.
badAddress :: IO answer
badAddress = throwIO (Client.InvalidUrlException "api.github.com/user" "Invalid URL")
