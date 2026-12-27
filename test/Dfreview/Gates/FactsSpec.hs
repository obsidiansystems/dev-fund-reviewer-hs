-- | "Dfreview.Gates.Facts" on an answer that GitHub gave, and on others in the
-- same form.
module Dfreview.Gates.FactsSpec (spec) where

import Data.Aeson (Value (..), object, parseJSON, toJSON, withObject, (.:), (.=))
import Data.Aeson.Types (parseEither, parseMaybe)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Dfreview.Board.TestAnswers (graphql)
import Dfreview.Gates.Deps.Types (OpenPull (..), Prior (..), PriorRef (..))
import Dfreview.Gates.Facts (readOpenPulls, readPriors, readProposalLabels)
import Dfreview.GitHub (Issue (..))
import Dfreview.StandIn (Call (..), answering, asking, issuesPath, milestoneIssue, proposalPull, pullAnswers, recordedAnswer, unreadable)
import Dfreview.Types.TestMilestone (openProposal)
import Test.Hspec
import Text.Read (readMaybe)

spec :: Spec
spec = do
  describe "readOpenPulls" readOpenPullsSpec
  describe "readPriors" readPriorsSpec
  describe "readProposalLabels" $ do
    noPr <- runIO plainIssue
    let named = noPr{issueTitle = "Some grant #912"}
    it "gives the labels of the known proposal's PR, or why they could not be read" $ do
      (gh, _) <- answering (pullAnswers 12 ["gitvote/open"] [])
      readProposalLabels gh named (Just openProposal) `shouldReturn` Right ["gitvote/open"]
      failing <- unreadable
      readProposalLabels failing named (Just openProposal) `shouldReturn` Left "GitHub answered 500"
    it "gives those of the PR that the issue names when no proposal is known, and none when it names none" $ do
      (gh, _) <- answering (pullAnswers 912 ["gitvote/open"] [])
      readProposalLabels gh named Nothing `shouldReturn` Right ["gitvote/open"]
      readProposalLabels gh noPr Nothing `shouldReturn` Right []

readOpenPullsSpec :: Spec
readOpenPullsSpec = do
  it "reads an open pull request with the path it changes, in one request" $ do
    answer <- recordedAnswer "open-pulls"
    (pulls, paths) <- asking (const (200, answer)) readOpenPulls
    pulls
      `shouldBe` Right
        [ OpenPull
            { openPullNumber = 11
            , openPullTitle = "Give the sample proposal six weeks"
            , openPullUrl = "https://github.com/canton-foundation/canton-dev-fund/pull/11"
            , openPullFiles = ["proposals/2026-12-Brackenfold-Labs-two-libraries.md"]
            , openPullAllRead = True
            }
        ]
    paths `shouldBe` ["/graphql"]

  it "reads the pages after the first too, and gives no list of more than three pages" $ do
    let reading pages = do
          (gh, _) <- answering (\call -> (200, page pages (oneFile 1 "MODIFIED") call))
          fmap (map openPullNumber) <$> readOpenPulls gh
    reading 3 `shouldReturn` Right [1, 2, 3]
    reading 4 `shouldReturn` Left "the Fund repository has more than 300 open pull requests"

  let readingFiles files list = asking (\call -> if callPath call == "/graphql" then (200, page 1 files call) else list) readOpenPulls
      renamed = object ["filename" .= String "proposals/new.md", "status" .= String "renamed", "previous_filename" .= String "proposals/old.md"]
      changed = object ["filename" .= String "README.md", "status" .= String "modified"]
      amending paths allRead =
        OpenPull
          { openPullNumber = 1
          , openPullTitle = "Amend the grant"
          , openPullUrl = "https://github.com/canton-foundation/canton-dev-fund/pull/1"
          , openPullFiles = paths
          , openPullAllRead = allRead
          }

  it "asks for the list of files of a pull request that renames one, and gives the old path too" $
    readingFiles (oneFile 1 "RENAMED") (200, toJSON [renamed])
      `shouldReturn` ( Right [amending ["proposals/new.md", "proposals/old.md"] True]
                     , ["/graphql", "/repos/canton-foundation/canton-dev-fund/pulls/1/files?per_page=100&page=1"]
                     )

  it "asks for that list for a pull request of an earlier page too" $ do
    (pulls, _) <- asking (\call -> (200, if callPath call == "/graphql" then page 2 (oneFile 1 "RENAMED") call else toJSON [renamed])) readOpenPulls
    fmap (map openPullAllRead) pulls `shouldBe` Right [True, True]

  it "asks for that list too when the query gave fewer files than GitHub counts, or none" $ do
    answers <- mapM (\files -> readingFiles files (200, toJSON [changed, renamed])) [oneFile 2 "MODIFIED", Null]
    map fst answers `shouldBe` replicate 2 (Right [amending ["README.md", "proposals/new.md", "proposals/old.md"] True])

  it "keeps the paths the query gave, as not all, when that list cannot be read or has the 3,000 files GitHub gives at most" $ do
    answers <- mapM (readingFiles (oneFile 3000 "MODIFIED")) [(500, Null), (200, toJSON (replicate 100 changed))]
    map fst answers `shouldBe` replicate 2 (Right [amending ["proposals/new.md"] False])
    -- the query, then one page of the list or all thirty
    map (length . snd) answers `shouldBe` [2, 31]

readPriorsSpec :: Spec
readPriorsSpec = do
  noPr <- runIO plainIssue
  let issue = noPr{issueTitle = "Some grant #912 - Milestone 3"}
      looking under refs gh = map (fmap (map issueNumber) . priorIssues) <$> readPriors gh under refs

  it "finds a milestone by its number among the milestone issues of the same proposal, with one search for all" $ do
    let pull number = "https://github.com/canton-foundation/canton-dev-fund/pull/" <> number
        found = [milestoneIssue time 941 (pull "912"), milestoneIssue time 942 (pull "913"), milestoneIssue time 943 ("Amends: #941\n" <> pull "912")]
    asking (const (200, searchAnswer 3 False found)) (looking issue [byNumber "1", byNumber "2"])
      `shouldReturn` ([Right [], Right [941]], ["/search/issues?q=repo:canton-foundation/canton-dev-fund+is:issue+in:title+912&per_page=100"])

  it "reads the issue that a milestone is named by, which a pull request is not, and searches for nothing" $ do
    let answer call
          | callPath call == issuesPath <> "5" = (200, milestoneIssue time 5 "")
          | otherwise = (200, proposalPull 6 ["updated_at" .= time, "pull_request" .= object []])
    asking answer (looking issue [byIssue 5, byIssue 6])
      `shouldReturn` ([Right [5], Right []], [issuesPath <> "5", issuesPath <> "6"])

  it "says why the issue could not be read, and why the search failed" $ do
    gh <- unreadable
    looking issue [byIssue 5, byNumber "1"] gh `shouldReturn` [Left "GitHub answered 500", Left "GitHub answered 500"]

  it "looks up no milestone by a search that GitHub cut short, or that found more issues than it gave" $ do
    let found = [milestoneIssue time 941 "https://github.com/canton-foundation/canton-dev-fund/pull/912"]
        searching total cutShort = do
          (gh, _) <- answering (const (200, searchAnswer total cutShort found))
          looking issue [byNumber "2"] gh
    searching 1 False `shouldReturn` [Right [941]]
    searching 1 True `shouldReturn` [Left "GitHub's search did not give every issue"]
    searching 2 False `shouldReturn` [Left "GitHub's search did not give every issue"]

  it "searches for nothing when the issue names no proposal PR, and says so" $
    asking (const (500, Null)) (looking noPr [byNumber "1"])
      `shouldReturn` ([Left "the issue names no proposal PR"], [])

  it "looks up twenty at most, and leaves the ones past them unread" $ do
    (priors, paths) <- asking (const (200, milestoneIssue time 5 "")) (looking issue (map byIssue [1 .. 21]))
    length paths `shouldBe` 20
    drop 19 priors `shouldBe` [Right [5], Left "the bot looks up at most 20"]

-- | An open issue titled Milestone 2, which names no proposal PR.
plainIssue :: IO Issue
plainIssue = either fail pure (parseEither parseJSON (milestoneIssue time 940 ""))

-- | A prior milestone that a text names by its number.
byNumber :: Text -> PriorRef
byNumber number = PriorRef{priorKey = "Milestone " <> number, priorQuote = "", priorSource = "issue", priorIssueNumber = Nothing, priorMilestone = Just number}

-- | What GitHub's search answers: how many issues it counts, whether it was cut
-- short, and the issues it gives.
searchAnswer :: Int -> Bool -> [Value] -> Value
searchAnswer total cutShort found = object ["total_count" .= total, "incomplete_results" .= cutShort, "items" .= found]

-- | A prior milestone that a text names by its issue.
byIssue :: Int -> PriorRef
byIssue number = (byNumber ""){priorIssueNumber = Just number, priorMilestone = Nothing}

-- | When the issues of these examples were opened.
time :: UTCTime
time = UTCTime (fromGregorian 2026 12 1) 0

-- | The page that a request asks for, in a list of so many pages. Each page
-- holds one pull request with these files, whose number is the page's and also
-- its cursor.
page :: Int -> Value -> Call -> Value
page pages files call = graphql (object ["repository" .= object ["pullRequests" .= object ["pageInfo" .= pageInfo, "nodes" .= [pull]]]])
  where
    number = maybe 1 (+ 1) (cursor >>= readMaybe)
    cursor = parseMaybe (withObject "request" (\o -> o .: "variables" >>= (.: "after"))) (callBody call)
    pageInfo = object ["hasNextPage" .= (number < pages), "endCursor" .= show number]
    pull =
      object
        [ "number" .= number
        , "title" .= ("Amend the grant" :: Text)
        , "url" .= ("https://github.com/canton-foundation/canton-dev-fund/pull/" <> show number)
        , "files" .= files
        ]

-- | The files of a pull request as the query gives them: how many it changes,
-- and one of them, with GitHub's word for the change.
oneFile :: Int -> Text -> Value
oneFile total change = object ["totalCount" .= total, "nodes" .= [object ["path" .= String "proposals/new.md", "changeType" .= change]]]
