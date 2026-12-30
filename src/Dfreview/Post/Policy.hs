{-# LANGUAGE ViewPatterns #-}

-- | The posting policy: who a comment may tag, which addresses it may
-- link, and what forbids posting it. Everything here is decided on the
-- text and the confirmed claims; nothing makes a call of its own.
--
-- The bot posts one comment, edited on reruns, and a short cc comment
-- when a run tags someone for the first time. It tags at most three
-- people, and the comment links only what the second read confirmed, what
-- the gates read, the pages the code checks name, the lines of the proposal
-- on which the criteria start or an amount for the milestone stands, the
-- comments of the delivery report or, when there is none, those the grantee
-- posted without a link or a picture, and the page of the review's own run.
module Dfreview.Post.Policy
  ( -- * Tags
    maxTags
  , TagPlan (..)
  , chooseTags
  , ccComment

    -- * What forbids posting
  , allowedTags
  , allowedLinks
  , linkProblems
  , checkPublish
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (Link (..), links)
import Dfreview.People (tagsFor)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Checks (checkSources)
import Dfreview.Post.Render.Criteria (criterionSources)
import Dfreview.Post.Render.Gates (gateSources)
import Dfreview.Post.Render.Notices (amountNotice)
import Dfreview.Post.Render.Sources (confirmedUrls, linkAddress)
import Dfreview.State (readState)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Milestone (ReportComment (..), Spec (..), contextDelivery, contextLater, contextSpec)
import Dfreview.Types.People (TagRule (..), Tagging (..))
import Dfreview.Types.Run (runPage)
import Dfreview.Types.Writes (StartArtifact (..))
import Dfreview.Write.Check (checkCc, checkComment)

-- | The most people one run tags.
maxTags :: Int
maxTags = 3

-- | Who a run asks for a look: the logins, the criteria they are asked
-- about, and who of them the bot has not tagged on the issue before.
data TagPlan = TagPlan
  { tagPlanTags :: [Text]
  , tagPlanFresh :: [Text]
  , tagPlanItems :: [Text]
  }
  deriving stock (Eq, Show)

-- | Who to tag for the heads-ups: the champions first, then the tagging
-- list for the heads-up criteria's areas and texts, never the grantee or
-- a login the list never tags, at most the list's @max_tags@ and never
-- more than three, and nobody when no criterion has a heads-up. Someone
-- the bot tagged on the issue before gets no new mention in a cc comment.
chooseTags
  :: Tagging
  -- ^ The tagging list.
  -> [Text]
  -- ^ The milestone's champions.
  -> [Text]
  -- ^ The grantee logins, who are never tagged.
  -> [Text]
  -- ^ The logins the bot tagged on this issue before.
  -> [Text]
  -- ^ The proposal's SIG areas.
  -> [(Text, Text)]
  -- ^ The criteria with a heads-up, as id and text.
  -> TagPlan
chooseTags tagging champions grantees before areas headsUps =
  TagPlan
    { tagPlanTags = tags
    , tagPlanFresh = [t | t <- tags, T.toLower t `notElem` map T.toLower before]
    , tagPlanItems = map fst headsUps
    }
  where
    tags = if null headsUps then [] else take (min maxTags (taggingMaxTags tagging)) (championsFirst <> listedOnly)
    championsFirst = [c | c <- champions, isTaggable c]
    listedOnly = [l | l <- tagsFor tagging areas texts, isTaggable l, T.toLower l `notElem` map T.toLower champions]
    texts = map snd headsUps
    isTaggable login =
      T.toLower login `notElem` map T.toLower (taggingNever tagging)
        && T.toLower login `notElem` map T.toLower grantees

-- | The cc comment, or 'Nothing' when nobody is tagged for the first
-- time: one line of tags, then one sentence naming the criteria.
ccComment :: TagPlan -> Maybe Text
ccComment (tagPlanFresh -> []) = Nothing
ccComment plan =
  Just
    ( T.unlines
        [ "cc " <> T.intercalate " " (map ("@" <>) (tagPlanFresh plan))
        , "The Milestone Review Bot's report on this issue has heads-ups on "
            <> sentenceList (tagPlanItems plan)
            <> ": criteria that need a person's quality call. This is automated output;"
            <> " the reviewers remain responsible for acceptance."
        ]
    )

-- | The logins a cc comment may tag, in lower case: the champions and the
-- people on the tagging list, never a grantee or a login the list never
-- tags.
allowedTags :: Tagging -> [Text] -> [Text] -> [Text]
allowedTags tagging champions grantees = nubOrd [login | login <- map T.toLower (champions <> listed), login `notElem` refused]
  where
    listed = concat (Map.elems (taggingAreas tagging)) <> concatMap tagRuleLogins (taggingTopics tagging)
    refused = map T.toLower (taggingNever tagging <> grantees)

-- | The addresses a comment may link, as Markdown reads them back from
-- its links: the web addresses among the sources of the claims the second
-- read confirmed, what the gates read, the pages the code checks name, the
-- lines of the proposal on which the criteria start or an amount for the
-- milestone stands, the comments of the delivery report itself or, when there
-- is none, those the grantee posted without a link or a picture, and the page
-- of the review's own run, whose artifacts keep the logs of the test host's
-- runs that the sandbox job could fetch.
allowedLinks :: ReviewData -> Rechecked -> Set Text
allowedLinks review rechecked = Set.fromList (mapMaybe linkAddress (confirmedUrls rechecked <> sourceUrls <> commentUrls) <> ownRun)
  where
    checks = reviewChecks review
    context = checksContext checks
    spec = contextSpec context
    -- what the gates read, the pages the code checks name, and the lines of the proposal
    sourceUrls =
      mapMaybe snd $
        concatMap gateSources (checksGates checks)
          <> concatMap checkSources (checksChecks checks)
          <> concatMap (criterionSources spec) (specCriteria spec)
          <> maybe [] snd (amountNotice context)
    commentUrls = map reportUrl (contextDelivery context <> contextLater context) <> checksBareComments checks
    ownRun = maybeToList (runPage (startRun (reviewStart review)))

-- | One problem for each address the comment would link, as GitHub reads
-- it (Markdown links, autolinks, bare addresses and links in HTML), that is
-- not allowed.
--
-- The renderer writes a link only for a confirmed source, what a gate read,
-- a page a code check names, a line of the proposal, a comment of the
-- grantee or the review's own run and shows every other address as code or as
-- text that GitHub does not link, so this finds nothing unless the renderer,
-- or an escape in it, is wrong. It is the check that holds the renderer to the
-- rule; it rewrites nothing.
linkProblems :: Set Text -> Text -> [Text]
linkProblems allowed body =
  [ "line " <> T.pack (show (linkLine link)) <> " links " <> linkUrl link <> ", which is not a source the final check confirmed"
  | link <- links body
  , not (Set.member (linkUrl link) allowed)
  ]

-- | The problems that forbid posting, or none: the bot comment starts with
-- the marker, its state line is one the bot reads back for this issue, it
-- fits, it mentions nobody, and no line of it starts with a command; the
-- cc comment is one line of @cc \@login@s, each allowed, and nothing below
-- it tags anyone. These are the writer's own checks
-- ("Dfreview.Write.Check"), run here first so that a comment the writer
-- would refuse fails the verify job instead.
checkPublish :: Int -> [Text] -> Text -> Maybe Text -> [Text]
checkPublish issue allowedLogins body cc =
  problemOf (checkComment body)
    <> ["the state line is not one the bot reads back for issue " <> T.pack (show issue) | isNothing (readState issue body)]
    <> maybe [] (problemOf . checkCc allowedLogins) cc
  where
    problemOf = either (: []) (const [])
