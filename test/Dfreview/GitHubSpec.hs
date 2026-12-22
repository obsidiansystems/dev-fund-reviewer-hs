-- | "Dfreview.GitHub": which requests are sent again. The loop that sends
-- a request again is scripted here: each try gets the next answer of the
-- script, and is sent at once, with no wait and no network.
module Dfreview.GitHubSpec (spec) where

import Control.Exception (AsyncException (..), SomeException, throwIO, toException)
import Control.Monad (forM_)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Dfreview.GitHub (graphqlWaits, retrying)
import Network.HTTP.Client qualified as Client
import Test.Hspec

spec :: Spec
spec = do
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
      retrying (\line -> modifyIORef' reports (<> [line])) atOnce id send `shouldReturn` 200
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

    it "does not send a read again after an answer of 404 or 403" $ do
      (missing, sentMissing) <- scripted [pure 404, pure 200]
      resending atOnce id missing `shouldReturn` 404
      sentMissing `shouldReturn` 1
      (refused, sentRefused) <- scripted [pure 403, pure 200]
      resending atOnce id refused `shouldReturn` 403
      sentRefused `shouldReturn` 1

    it "does not send a read again after an answer of 500 or 429" $
      forM_ [500, 429] $ \code -> do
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

    it "sends a write once, since it is given no waits: GitHub may have carried out a try whose answer failed" $ do
      (send, sent) <- scripted [pure 502, pure 201]
      resending [] id send `shouldReturn` 502
      sent `shouldReturn` 1

  describe "graphqlWaits" $ do
    it "sends a query again after 2, 4, 8 and 16 seconds, as with the model's API, and a mutation once" $ do
      graphqlWaits "query { viewer { login } }" `shouldBe` [2, 4, 8, 16]
      graphqlWaits "mutation { updateProjectV2ItemFieldValue }" `shouldBe` []

    it "sends a query in its shorthand form or after white space again, and a mutation after white space once" $ do
      graphqlWaits "\n  query { viewer { login } }" `shouldBe` [2, 4, 8, 16]
      graphqlWaits "{ viewer { login } }" `shouldBe` [2, 4, 8, 16]
      graphqlWaits "\n  { viewer { login } }" `shouldBe` [2, 4, 8, 16]
      graphqlWaits "\n  mutation { updateProjectV2ItemFieldValue }" `shouldBe` []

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
          first : rest -> writeIORef left rest >> first
  pure (send, readIORef sent)

-- | 'retrying' whose reports nobody reads.
resending :: [Int] -> (answer -> Int) -> IO answer -> IO answer
resending = retrying (const (pure ()))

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
