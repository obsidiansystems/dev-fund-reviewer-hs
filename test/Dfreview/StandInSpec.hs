-- | Whether the GitHub in memory answers as the real one does.
module Dfreview.StandInSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.GitHub (GhError (..), GitHub (..), ghGet, ghGetAll, ghPost)
import Dfreview.StandIn (Call (..), answering, answeringAfter)
import Network.HTTP.Client (httpLbs, parseRequest)
import Test.Hspec

spec :: Spec
spec = describe "a GitHub in memory" $ do
  it "gives every page of a list, and an answer that is no success as an error" $ do
    (gh, calls) <- answering (\call -> if "&page=1" `T.isSuffixOf` callPath call then (200, toJSON [1 .. 100 :: Int]) else (200, toJSON [101 :: Int]))
    ghGetAll gh 3 "repos/acme/sdk/issues/7/comments" `shouldReturn` Right [1 .. 101 :: Int]
    map callPath <$> calls `shouldReturn` ["/repos/acme/sdk/issues/7/comments?per_page=100&page=1", "/repos/acme/sdk/issues/7/comments?per_page=100&page=2"]
    (gone, _) <- answering (const (404, Null))
    (ghGet gone "repos/acme/sdk" :: IO (Either GhError Value)) `shouldReturn` Left GhNotFound

  it "keeps the body and the token of a request that writes" $ do
    (gh, calls) <- answering (const (201, object ["id" .= (5 :: Int)]))
    let body = object ["body" .= ("hello" :: Text)]
    _ <- ghPost gh{gitHubToken = Just "a-token"} "repos/acme/sdk/issues/7/comments" body :: IO (Either GhError Value)
    calls `shouldReturn` [Call{callMethod = "POST", callPath = "/repos/acme/sdk/issues/7/comments", callBody = body, callToken = Just "a-token"}]

  it "answers a request without TLS too, in place of the network, and keeps no body where the request has none" $ do
    (gh, calls) <- answering (const (200, Null))
    request <- parseRequest "http://localhost/repos/acme/sdk"
    _ <- httpLbs request (gitHubManager gh)
    calls `shouldReturn` [Call{callMethod = "GET", callPath = "/repos/acme/sdk", callBody = Null, callToken = Nothing}]

  it "answers a request by the requests before it, in order" $ do
    (gh, _) <- answeringAfter (\earlier _ -> (200, toJSON (map callPath earlier)))
    let ask path = ghGet gh path :: IO (Either GhError [Text])
    mapM ask ["repos/acme/sdk", "repos/acme/app", "repos/acme/sdk"] `shouldReturn` [Right [], Right ["/repos/acme/sdk"], Right ["/repos/acme/sdk", "/repos/acme/app"]]
