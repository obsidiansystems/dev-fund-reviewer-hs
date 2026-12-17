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
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (Comment (..), GitHub (..), Issue (..), ghGet, isBotLogin)
import Dfreview.People (isReviewer)
import Dfreview.People.Org (sameOrg, splitOrgs)
import Dfreview.Types.Milestone (Proposal (..), Spec (..))
import Dfreview.Types.People (FundLists (..), Grant (..), Person (..), peopleByLogin)
import Dfreview.Types.State (BotState (..))

-- | The grantee set of a milestone issue, as logins in lower case. Only a
-- merged proposal PR makes its author, the authors of its commits and the
-- logins grantees.yml lists for it grantees; the links a listed reviewer
-- made and the conflict rule hold in every case, and the rule counts the
-- organizations grantees.yml lists for the PR whether or not it is merged.
resolveGrantees :: GitHub -> FundLists -> BotState -> Spec -> Issue -> [Comment] -> IO [Text]
resolveGrantees gh lists state spec issue comments =
  case specProposal spec of
    Nothing -> pure (granteeSet state lists orgs Nothing issue comments)
    Just proposal
      | isNothing (proposalMergedAt proposal) ->
          pure (granteeSet state lists orgs Nothing issue comments)
      | otherwise -> do
          commits <- commitAuthors gh (proposalPr proposal)
          pure (granteeSet state lists orgs (Just (proposalPr proposal, proposalAuthor proposal, commits)) issue comments)
  where
    orgs = grantOrganizations spec lists

-- | The authors of a proposal PR's commits, at most three pages of 100.
commitAuthors :: GitHub -> Int -> IO [Text]
commitAuthors gh pr = mapMaybe commitAuthorLogin <$> go (1 :: Int) []
  where
    go page acc
      | page > 3 = pure (concat acc)
      | otherwise = do
          answer <-
            ghGet
              gh
              ( "repos/"
                  <> fundRepo
                  <> "/pulls/"
                  <> T.pack (show pr)
                  <> "/commits?per_page=100&page="
                  <> T.pack (show page)
              )
          case answer of
            Right page1
              | length page1 == 100 -> go (page + 1) (page1 : acc)
              | otherwise -> pure (concat (page1 : acc))
            Left _ -> pure (concat acc)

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
      , isReviewer (listsPeople lists) login
      , fromGrantOrg login
      ]
    fromGrantOrg login = case maybePerson login of
      Nothing -> False
      Just person -> any (\org -> any (sameOrg org) orgs) (personOrgs person)
    maybePerson login =
      Map.lookup (T.toLower login) (peopleByLogin (listsPeople lists))

-- | The extra logins a grant lists, by its proposal PR.
grantLoginsFor :: FundLists -> Int -> [Text]
grantLoginsFor lists pr =
  concatMap grantLogins [grant | grant <- listsGrants lists, grantPr grant == pr]

-- | The grant's organizations, for the conflict rule: the proposal's
-- @Organization@ field, split into the names it gives, and the entry of the
-- grant in @grantees.yml@.
grantOrganizations :: Spec -> FundLists -> [Text]
grantOrganizations spec lists = specOrgs <> grantFileOrgs
  where
    specOrgs = maybe [] splitOrgs (specOrganization spec)
    grantFileOrgs = case specProposal spec of
      Nothing -> []
      Just proposal -> concat [grantOrgs grant | grant <- listsGrants lists, grantPr grant == proposalPr proposal]
