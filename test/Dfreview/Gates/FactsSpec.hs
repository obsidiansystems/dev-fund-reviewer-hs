-- | "Dfreview.Gates.Facts" on an answer that GitHub gave, and on pages in the
-- same form.
module Dfreview.Gates.FactsSpec (spec) where

import Data.Aeson (Value, object, withObject, (.:), (.=))
import Data.Aeson.Types (parseMaybe)
import Data.Text (Text)
import Dfreview.Board.TestAnswers (graphql)
import Dfreview.Gates.Deps.Types (OpenPull (..))
import Dfreview.Gates.Facts (readOpenPulls)
import Dfreview.StandIn (Call (..), answering, recordedAnswer)
import Test.Hspec
import Text.Read (readMaybe)

spec :: Spec
spec = describe "readOpenPulls" $ do
  it "reads an open pull request with the path it changes" $ do
    answer <- recordedAnswer "open-pulls"
    (gh, _) <- answering (const (200, answer))
    readOpenPulls gh
      `shouldReturn` Right
        [ OpenPull
            { openPullNumber = 11
            , openPullTitle = "Give the sample proposal six weeks"
            , openPullUrl = "https://github.com/canton-foundation/canton-dev-fund/pull/11"
            , openPullFiles = ["proposals/2026-12-Brackenfold-Labs-two-libraries.md"]
            }
        ]

  it "reads the pages after the first too, and gives no list of more than three pages" $ do
    let reading pages = do
          (gh, _) <- answering (\call -> (200, page pages call))
          fmap (map openPullNumber) <$> readOpenPulls gh
    reading 3 `shouldReturn` Right [1, 2, 3]
    reading 4 `shouldReturn` Left "the Fund repository has more than 300 open pull requests"

-- | The page that a request asks for, in a list of so many pages. Each page
-- holds one pull request, whose number is the page's and also its cursor.
page :: Int -> Call -> Value
page pages call = graphql (object ["repository" .= object ["pullRequests" .= object ["pageInfo" .= pageInfo, "nodes" .= [pull]]]])
  where
    number = maybe 1 (+ 1) (cursor >>= readMaybe)
    cursor = parseMaybe (withObject "request" (\o -> o .: "variables" >>= (.: "after"))) (callBody call)
    pageInfo = object ["hasNextPage" .= (number < pages), "endCursor" .= show number]
    pull = object ["number" .= number, "title" .= ("Amend the grant" :: Text), "url" .= ("https://github.com/canton-foundation/canton-dev-fund/pull/" <> show number)]
