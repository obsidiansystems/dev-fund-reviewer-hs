-- | Who the milestone's champions are: the accounts that the proposal's
-- Champion line gives, or else assignees of its pull request. 'championOf'
-- holds the rule for the line.
module Dfreview.Champion
  ( findChampions
  , championOf
  , isChampion
  , namedReviewer
  , assigneeChampions
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (GitHub (..), Pull (..), failRead, getPull, isBotLogin)
import Dfreview.Markdown (mentions)
import Dfreview.People.Org (sameOrg)
import Dfreview.Text.Letters (readAs)
import Dfreview.Types.Milestone (Proposal (..), Spec (..))
import Dfreview.Types.People (People (..), Person (..), Role (..))

-- | The milestone's champions, by the first rule that names someone:
--
--  * (a) the @\@login@s on the proposal's @Champion:@ line;
--  * (b) the one listed reviewer whom the line names in words ('namedReviewer');
--  * (c) the assignees of the proposal PR, other than its author and the
--    grantees, who are listed reviewers with role committee or foundation.
--
-- Fails when those assignees cannot be read, since the champion gate would
-- otherwise say that the bot could not tell the champion's account.
findChampions :: GitHub -> People -> [Text] -> Spec -> IO [Text]
findChampions gh people grantees spec =
  case championOf people grantees spec of
    Just logins -> pure logins
    Nothing -> case specProposal spec of
      Nothing -> pure []
      Just proposal -> do
        answer <- getPull gh fundRepo (proposalPr proposal)
        pull <- either (failRead "the assignees of the proposal PR") pure answer
        pure (assigneeChampions people grantees (proposalAuthor proposal) (pullAssignees pull))

-- | The rule, without the read of the proposal PR's assignees. Each statement
-- of the champion field is read on its own and the logins they give are
-- combined, because both rules match one statement: rule (a) takes the
-- @\@logins@ written in it, and rule (b) reads the name it starts with when it
-- writes none. Of two statements read together, rule (b) would see only the
-- first name.
championOf :: People -> [Text] -> Spec -> Maybe [Text]
championOf people _grantees spec = case logins of
  [] -> Nothing
  _ -> Just logins
  where
    logins = nubOrd (concatMap stated (specChampionLines spec))
    stated line = case [login | login <- mentions line, not (isBotLogin login)] of
      [] -> maybe [] pure (namedReviewer people line)
      mentioned -> mentioned

-- | Whether a login is one of the milestone's champions. Logins match
-- without case.
isChampion :: [Text] -> Text -> Bool
isChampion champions login = T.toLower login `elem` map T.toLower champions

-- | The login of the listed reviewer whom the Champion line names in words,
-- when exactly one fits. The name ends at the line's first comma or bracket,
-- as in "Alice Dev, Acme" and "Alice Dev (Acme)". One word is a listed login,
-- or a name that counts only with an organization of that reviewer after it.
namedReviewer :: People -> Text -> Maybe Text
namedReviewer people line = case filter fits (everyone people) of
  [person] -> Just (personLogin person)
  _ -> Nothing
  where
    (name, organization) = T.break (\c -> c == ',' || c == '(') line
    wanted = nameWords name
    fits person = case wanted of
      [word]
        | word == T.toLower (personLogin person) -> True
        | otherwise -> hasName person && any (sameOrg organization) (personOrgs person)
      _ -> hasName person
    hasName person = (nameWords <$> personName person) == Just wanted
    -- without accents and case
    nameWords = T.words . T.toLower . readAs

-- | The assignees of the proposal PR who may be its champion: listed
-- reviewers with role committee or foundation, other than the PR's author
-- and the grantees.
assigneeChampions :: People -> [Text] -> Text -> [Text] -> [Text]
assigneeChampions people grantees author assignees =
  [ T.toLower login
  | login <- assignees
  , not (isBotLogin login)
  , T.toLower login /= T.toLower author
  , notElem (T.toLower login) (map T.toLower grantees)
  , hasRole people Committee login || hasRole people Foundation login
  ]
  where
    hasRole ppl role login = maybe False (elem role . personRoles) (Map.lookup (T.toLower login) (peopleByLogin ppl))

-- | The listed reviewers, in the map's order.
everyone :: People -> [Person]
everyone = foldr (:) [] . peopleByLogin
