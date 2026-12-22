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
  , pageAnswer
  , scanAnswerOf
  , runLogAnswer
  ) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.ByteString.Lazy qualified as BL
import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Agent.Tools.Common (dataBlock, teamText, textField, window)
import Dfreview.Registry (Published (..))
import Dfreview.Types.Check (Check (..), Status (..), findingId)
import Dfreview.Types.Claim (Ecosystem (..))
import Dfreview.Types.Milestone (Context (..), Criterion (..), IssueRef (..), Proposal (..), ReportComment (..), Spec (..))
import Dfreview.Types.Sandbox (LogFile (..), RunRecord (..))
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

-- | The milestone texts of the review, numbered by line.
milestoneAnswer :: Facts -> Value
milestoneAnswer facts =
  object
    [ "items" .= map criterionOf (specCriteria (contextSpec context))
    , "issue_body" .= teamText (issueRefBody (contextIssue context))
    , "proposal" .= maybe Null (teamText . proposalText) (specProposal (contextSpec context))
    ]
  where
    context = factsContext facts
    criterionOf item = object ["id" .= criterionId item, "text" .= criterionText item, "line" .= criterionLine item]

-- | The report comments, each numbered by line.
reportAnswer :: Facts -> Value
reportAnswer facts =
  object ["comments" .= map commentOf (contextDelivery context <> contextLater context)]
  where
    context = factsContext facts
    commentOf comment = object ["id" .= reportId comment, "body" .= teamText (reportBody comment)]

-- | The code checks, each with the finding id a claim cites.
checksAnswer :: Facts -> Value
checksAnswer facts = object ["checks" .= map checkOf (factsChecks facts)]
  where
    checkOf check =
      object
        [ "id" .= findingId check
        , "rule" .= checkRule check
        , "status" .= statusWord (checkStatus check)
        , "subject" .= checkSubject check
        , "detail" .= checkDetail check
        ]
    statusWord = \case
      Pass -> "pass" :: Text
      Fail -> "fail"
      Unverified -> "unverified"

-- | The paths of a repository that start with the prefix.
filesAnswer :: Sources -> Text -> Text -> Value
filesAnswer sources repo prefix = case sourceFiles sources repo of
  Nothing -> unreadRepository repo
  Just paths -> object ["repo" .= repo, "paths" .= [T.pack path | path <- paths, prefix `T.isPrefixOf` T.pack path]]

-- | The answer about a repository whose files the review did not read.
unreadRepository :: Text -> Value
unreadRepository repo = object ["error" .= ("the review read no repository named " <> repo)]

-- | The first 100 hits of a search, as one data block, with the id that names it.
searchAnswer :: Text -> [Hit] -> Value
searchAnswer ident hits =
  object
    [ "search_id" .= ident
    , "hit_count" .= length hits
    , "hits" .= dataBlock "code" (T.unlines [T.pack (hitPath hit) <> ":" <> T.pack (show (hitLine hit)) <> ": " <> hitText hit | hit <- take 100 hits])
    ]

-- | The versions a registry has, with their publish times.
versionsAnswer :: Text -> Text -> Either Text [Published] -> Value
versionsAnswer eco name history = case history of
  Left why -> object ["error" .= why]
  Right published ->
    object
      [ "ecosystem" .= eco
      , "name" .= name
      , "versions" .= [object ["version" .= publishedVersion p, "published" .= publishedAt p] | p <- take 100 published]
      ]

-- | The releases and tags GitHub lists.
releasesAnswer :: Text -> Either Text [Release] -> Value
releasesAnswer repo history = case history of
  Left why -> object ["error" .= why]
  Right releases ->
    object
      [ "repo" .= repo
      , "releases" .= [object ["tag" .= releaseTag r, "published" .= releaseAt r, "release" .= releaseIsRelease r] | r <- releases]
      ]

-- | A page's text, cut at 20,000 characters, in a data block.
pageAnswer :: Text -> Either Text Text -> Value
pageAnswer url page = case page of
  Left why -> object ["error" .= why]
  Right text -> object ["url" .= url, "text" .= dataBlock "web" (T.take 20000 text)]

-- | A Scan answer as JSON in a data block, or why it could not be read.
scanAnswerOf :: Text -> Either Text Value -> Value
scanAnswerOf path answer = case answer of
  Left why -> object ["error" .= why]
  Right value -> object ["path" .= path, "answer" .= dataBlock "scan" (TE.decodeUtf8Lenient (BL.toStrict (encode value)))]

-- | The log of a run, numbered, at most 400 lines at a time.
runLogAnswer :: Facts -> Sources -> Value -> IO Value
runLogAnswer facts sources input = case find ((== runId) . recordId) (factsRuns facts) of
  Nothing -> pure (object ["error" .= ("no run " <> runId)])
  Just record -> case recordLog record of
    Nothing -> pure (object ["error" .= ("run " <> runId <> " has no log")])
    Just logFile -> do
      content <- sourceLog sources (logName logFile)
      pure $ case content of
        Nothing -> object ["error" .= ("the log of run " <> runId <> " is not there")]
        Just text -> case window input text of
          Left why -> object ["error" .= why]
          Right shown -> object ["run" .= runId, "lines" .= dataBlock "log" shown]
  where
    runId = textField input "run_id"
