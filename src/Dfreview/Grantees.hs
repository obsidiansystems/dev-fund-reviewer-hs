-- | The grantee set of a milestone issue: who may start a review and whose
-- report counts as the delivery. It reads the Fund repository and the
-- issue; 'granteeSet' holds the rule.
module Dfreview.Grantees
  ( resolveGrantees
  , granteeSet
  , grantOrganizations
  , CommitAuthor (..)
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:?))
import Data.Maybe (isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (Comment (..), GitHub (..), Issue (..), failRead, ghGetAll, isBotLogin)
import Dfreview.People (isReviewerFrom)
import Dfreview.People.Org (splitOrgs)
import Dfreview.Types.Milestone (Proposal (..), Spec (..))
import Dfreview.Types.People (FundLists (..), Grant (..))
import Dfreview.Types.State (BotState (..))

-- | The grantee set of a milestone issue, as logins in lower case. Only a
-- merged proposal PR makes its author, the authors of its commits and the
-- logins grantees.yml lists for it grantees; the links a listed reviewer
-- made and the conflict rule hold in every case, and the rule counts the
-- organizations grantees.yml lists for the PR whether or not it is merged.
resolveGrantees :: GitHub -> FundLists -> BotState -> Spec -> Issue -> [Comment] -> IO [Text]
resolveGrantees gh lists state spec issue comments =
  case specProposal spec of
    Nothing -> pure (granteesWith Nothing)
    Just proposal
      | isNothing (proposalMergedAt proposal) -> pure (granteesWith Nothing)
      | otherwise -> do
          commits <- commitAuthors gh (proposalPr proposal)
          pure (granteesWith (Just (proposalPr proposal, proposalAuthor proposal, commits)))
  where
    granteesWith merged = granteeSet state lists (grantOrganizations spec lists) merged issue comments

-- | The authors of a proposal PR's commits. GitHub lists at most 250 commits
-- of a pull request, so three pages are all of them. Fails when they cannot
-- be read, since a grantee left out would be refused.
commitAuthors :: GitHub -> Int -> IO [Text]
commitAuthors gh pr = do
  answer <- ghGetAll gh 3 ("repos/" <> fundRepo <> "/pulls/" <> T.pack (show pr) <> "/commits")
  mapMaybe commitAuthorLogin <$> either (failRead "the commits of the proposal PR") pure answer

-- | The author of a commit, as GitHub lists the commits of a pull request:
-- the login of the author's account, or nothing when the commit's e-mail
-- address matches no account or the account is a bot.
newtype CommitAuthor = CommitAuthor {commitAuthorLogin :: Maybe Text}

instance FromJSON CommitAuthor where
  parseJSON = withObject "commit" $ \o ->
    CommitAuthor <$> (o .:? "author" >>= maybe (pure Nothing) person)
    where
      person = withObject "author" $ \a -> do
        -- GitHub's schema also allows an empty object for an author.
        login <- a .:? "login"
        kind <- a .:? "type"
        pure (if kind == Just ("Bot" :: Text) then Nothing else login)

-- | The rule, without the reads: the merged proposal PR's author and the
-- authors of its commits, the logins grantees.yml lists for the PR, the
-- report authors a listed reviewer linked with @/verify \@login@, and the
-- issue's author and commenters who are listed reviewers from one of the
-- grant's organizations ('grantOrganizations'). Bots are never grantees.
granteeSet :: BotState -> FundLists -> [Text] -> Maybe (Int, Text, [Text]) -> Issue -> [Comment] -> [Text]
granteeSet state lists orgs merged issue comments =
  Set.toList (foldl' add Set.empty sources)
  where
    add acc login = Set.insert (T.toLower login) acc
    sources =
      concat
        [ maybe [] (\(_, author, _) -> [author | not (isBotLogin author)]) merged
        , maybe [] (\(_, _, commits) -> filter (not . isBotLogin) commits) merged
        , maybe [] (\(pr, _, _) -> grantLoginsFor lists pr) merged
        , stateLinked state
        , organizationGrantees
        ]
    organizationGrantees =
      [ T.toLower login
      | login <- issueAuthor issue : map commentAuthor comments
      , not (isBotLogin login)
      , isReviewerFrom (listsPeople lists) orgs login
      ]

-- | The extra logins a grant lists, by its proposal PR.
grantLoginsFor :: FundLists -> Int -> [Text]
grantLoginsFor lists pr =
  concatMap grantLogins [grant | grant <- listsGrants lists, grantPr grant == pr]

-- | The organizations a grant lists, by its proposal PR.
grantOrgsFor :: FundLists -> Int -> [Text]
grantOrgsFor lists pr =
  concatMap grantOrgs [grant | grant <- listsGrants lists, grantPr grant == pr]

-- | The grant's organizations, for the conflict rule: the organization the
-- proposal names, split into the names it gives, and the entry of the grant
-- in @grantees.yml@.
grantOrganizations :: Spec -> FundLists -> [Text]
grantOrganizations spec lists = specOrgs <> grantFileOrgs
  where
    specOrgs = maybe [] splitOrgs (specOrganization spec)
    grantFileOrgs = maybe [] (grantOrgsFor lists . proposalPr) (specProposal spec)
