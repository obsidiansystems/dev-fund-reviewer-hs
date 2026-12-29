-- | The JSON each reading tool answers with, one function per tool. Each
-- function turns what a source gave into the answer the model reads,
-- wrapping text from outside in a data block and saying why when a source
-- had nothing.
module Dfreview.Agent.Tools.Answers
  ( ecosystemOf
  , milestoneAnswer
  , reportAnswer
  , checksAnswer
  , filesAnswer
  , unreadRepository
  , searchAnswer
  , versionsAnswer
  , releasesAnswer
  , changesAnswer
  , pageAnswer
  , scanAnswerOf
  , runLogAnswer
  , listCap
  , pageCap
  , linkCap
  ) where

import Data.Aeson (Value (..), object, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Agent.Tools.Common (block, checksOrigin, teamText, textField, window)
import Dfreview.Agent.Wire (failure, jsonText)
import Dfreview.Checks.Report (cutOthers)
import Dfreview.Markdown (shownChars, visible)
import Dfreview.Page (Page (..))
import Dfreview.Page.Pull (Comparison (..), comparisonLines)
import Dfreview.Registry (Published (..), newestFirst)
import Dfreview.Text (day, numberLines, plural)
import Dfreview.Types.Check (Check (..), findingId)
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..), contextMergeDay)
import Dfreview.Verify.Claims.Runs (runLog, runOf)
import Dfreview.Verify.Sources (Facts (..), Release (..), Sources (..))
import Dfreview.Workspace (Hit (..))

-- | The ecosystem a tool input names, read without case.
ecosystemOf :: Text -> Maybe Ecosystem
ecosystemOf name = case T.toLower name of
  "npm" -> Just Npm
  "crates" -> Just Crates
  "crates.io" -> Just Crates
  "pypi" -> Just Pypi
  _ -> Nothing

-- | The milestone texts of the review, numbered by line, and the day on which
-- the proposal was merged.
milestoneAnswer :: Facts -> Value
milestoneAnswer facts =
  object
    [ "items" .= map criterionOf (specCriteria (contextSpec context))
    , "issue_body" .= teamText (issueRefBody (contextIssue context))
    , "proposal" .= maybe Null (teamText . proposalText) (specProposal (contextSpec context))
    , "proposal_merged" .= contextMergeDay context
    ]
  where
    context = factsContext facts
    criterionOf item = object ["id" .= criterionId item, "text" .= block "team" (criterionText item), "line" .= criterionLine item]

-- | The report comments, the grantee's from before the report, and those
-- that other accounts posted before it, each numbered by line. Those from
-- before the report have the day of their last edit, which can be after it.
-- With the numbers those of other accounts can pass the limit of 'cutOthers'
-- again.
reportAnswer :: Facts -> Value
reportAnswer facts =
  object
    [ "comments" .= map (object . commentOf) (contextDelivery context <> contextLater context)
    , "earlier" .= map (dated commentOf) (contextEarlier context)
    , "others" .= map (dated otherOf) (cutOthers (map numbered (contextOthers context)))
    ]
  where
    context = factsContext facts
    commentOf comment = ["id" .= reportId comment, "body" .= teamText (reportBody comment)]
    otherOf comment = ["id" .= reportId comment, "account" .= theirs (reportAuthor comment), "body" .= theirs (reportBody comment)]
    dated fields comment = object (fields comment <> ["posted" .= day (reportCreatedAt comment), "edited" .= fmap day (reportEditedAt comment)])
    numbered comment = comment{reportBody = numberLines (reportBody comment)}
    theirs = block "another account"

-- | The code checks, each with the finding id a claim cites. A subject and
-- a detail can quote the delivery, so each is in a data block.
checksAnswer :: Facts -> Value
checksAnswer facts = object ["checks" .= map checkOf (factsChecks facts)]
  where
    checkOf check =
      object
        [ "id" .= findingId check
        , "rule" .= checkRule check
        , "status" .= checkStatus check
        , "subject" .= block checksOrigin (checkSubject check)
        , "detail" .= block checksOrigin (checkDetail check)
        ]

-- | The paths of a repository that start with the prefix, both as a reader
-- sees them, as a JSON list in a data block.
filesAnswer :: Sources -> Text -> Text -> Value
filesAnswer sources repo prefix = case sourceFiles sources repo of
  Nothing -> unreadRepository repo
  Just paths -> object ["repo" .= repo, "paths" .= block "code" (jsonText (listed paths))]
  where
    listed = filter (shownChars prefix `T.isPrefixOf`) . map (shownChars . T.pack)

-- | The answer about a repository whose files the review did not read.
unreadRepository :: Text -> Value
unreadRepository repo = failure ("the review read no repository named " <> repo)

-- | The most hits of a search, or versions of a package, that an answer lists.
listCap :: Int
listCap = 100

-- | The first 100 hits of a search, as one data block, with the id that names it.
searchAnswer :: Text -> [Hit] -> Value
searchAnswer ident hits =
  object
    [ "search_id" .= ident
    , "hit_count" .= length hits
    , "hits" .= block "code" (T.unlines (map hitRow (take listCap hits)))
    ]
  where
    hitRow hit = T.pack (hitPath hit) <> ":" <> T.pack (show (hitLine hit)) <> ": " <> hitText hit

-- | The newest 100 versions of a package, newest first, with their publish
-- times and the count of all its versions. Each version is in a data block,
-- as the team's word.
versionsAnswer :: Text -> Text -> Either Text [Published] -> Value
versionsAnswer eco name history = case history of
  Left why -> failure why
  Right published ->
    object
      [ "ecosystem" .= eco
      , "name" .= name
      , "version_count" .= length published
      , "versions" .= map versionRow (take listCap (newestFirst published))
      ]
  where
    versionRow p = object ["version" .= block "team" (publishedVersion p), "published" .= publishedAt p]

-- | The releases and tags GitHub lists, each tag in a data block as the
-- team's word.
releasesAnswer :: Text -> Either Text [Release] -> Value
releasesAnswer repo history = case history of
  Left why -> failure why
  Right releases ->
    object
      [ "repo" .= repo
      , "releases" .= [object ["tag" .= block "team" (releaseTag r), "published" .= releaseAt r, "release" .= releaseIsRelease r] | r <- releases]
      ]

-- | What changed between two versions of a repository, by GitHub's comparison
-- at this address: the files it lists and the commits, in a data block, and
-- how many there are.
changesAnswer :: Text -> Either Text Comparison -> Value
changesAnswer url comparison = case comparison of
  Left why -> failure why
  Right found ->
    object
      [ "url" .= url
      , "file_count" .= length (comparedFiles found)
      , "commit_count" .= comparedCommitCount found
      , "changes" .= block "code" (T.unlines (comparisonLines found))
      ]

-- | The most characters of a page that an answer shows.
pageCap :: Int
pageCap = 20_000

-- | The most links of a page that an answer lists.
linkCap :: Int
linkCap = 100

-- | A part of a page's text, counted from 1, in a data block, and which of
-- how many it is when the page has more than one. The first part comes with
-- the page's links. Why a page could not be read is in a data block too,
-- since it can repeat the address and the media type that the page's server
-- gave.
pageAnswer :: Text -> Int -> Either Text Page -> Value
pageAnswer url part answer = case answer of
  Left why -> failure (block "web" why)
  Right page -> case drop (part - 1) parts of
    shown : _
      | part > 0 ->
          object $
            ["url" .= url, "text" .= block "web" shown]
              <> ["part" .= (T.pack (show part) <> " of " <> T.pack (show count)) | count > 1]
              <> ["links" .= block "web" (T.intercalate "\n" listed) | part == 1, not (null listed)]
    _ -> failure ("the page has " <> plural count "part")
    where
      -- a page without text has one part
      parts = T.take pageCap text : drop 1 (T.chunksOf pageCap text)
      count = length parts
      text = visible (pageText page)
      (first, others) = splitAt linkCap (pageLinks page)
      listed = first <> [plural (length others) "more link" | not (null others)]

-- | A Scan answer as JSON in a data block, or why it could not be read. A
-- reader sees JSON as it is written, so what looks like an HTML comment stays.
scanAnswerOf :: Text -> Either Text Value -> Value
scanAnswerOf path answer = case answer of
  Left why -> failure why
  Right value -> object ["path" .= path, "answer" .= block "scan" (jsonText value)]

-- | The log of a run, numbered as it is written, at most 400 lines at a time.
runLogAnswer :: Facts -> Sources -> Value -> IO Value
runLogAnswer facts sources input = case runOf facts runId of
  Nothing -> pure (failure ("no run " <> runId))
  Just record -> do
    content <- runLog sources record
    pure $ case window input =<< content of
      Left why -> failure why
      Right shown -> object ["run" .= runId, "lines" .= block "log" shown]
  where
    runId = textField input "run_id"
