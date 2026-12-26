-- | The milestone's champions: the listed reviewers who answer for it, the
-- grantees of the grant, and the spec. 'championOf' holds the rule and is
-- where the tests are.
module Dfreview.Champion
  ( findChampions
  , championOf
  , isChampion
  , nameLogin
  , assigneeChampions
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.GitHub (GitHub (..), Pull (..), failRead, getPull, isBotLogin)
import Dfreview.Markdown (mentions)
import Dfreview.Types.Milestone (Proposal (..), Spec (..))
import Dfreview.Types.People (People (..), Person (..), Role (..))

-- | The milestone's champions, by the first rule that names someone:
--
--  * (a) the @\@login@s on the proposal's @Champion:@ line;
--  * (b) the line's name, when exactly one listed reviewer has it;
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
-- @\@logins@ written in it, and rule (b) matches the name it gives when it
-- writes none. Read together, "Alice Smith, Alice Smith (SIG lead)" is a name
-- no reviewer has, and a proposal that states its champion twice has none.
championOf :: People -> [Text] -> Spec -> Maybe [Text]
championOf people _grantees spec = case logins of
  [] -> Nothing
  _ -> Just logins
  where
    logins = nubOrd (concatMap stated (specChampionLines spec))
    stated line = case [login | login <- mentions line, not (isBotLogin login)] of
      [] -> maybe [] pure (nameLogin people line)
      mentioned -> mentioned

-- | Whether a login is one of the milestone's champions. Logins match
-- without case.
isChampion :: [Text] -> Text -> Bool
isChampion champions login = T.toLower login `elem` map T.toLower champions

-- | The listed reviewer whose name the Champion line gives, when exactly
-- one has it. A name of one word, as a login alone is, names nobody.
nameLogin :: People -> Text -> Maybe Text
nameLogin people line
  | length (T.words line) < 2 = Nothing
  | otherwise = case nameMatches of
      [person] -> Just (personLogin person)
      _ -> Nothing
  where
    nameMatches =
      [person | person <- everyone people, nameKey (personName person) == nameKeyLine line]
    nameKeyLine text = nameKey (Just (T.strip text))
    nameKey name = T.words (T.toLower (fromMaybe "" name))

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
