-- | The three Fund-side lists (their examples are in @fund/@) as the bot
-- holds them, and what a login is on a grant: who is a listed reviewer, who
-- is staff of one of the bot's two teams, and who counts as the grantee
-- under the conflict rule. The lists live in the Fund's repository, under
-- @.github/dev-fund-reviewer/@, and change by pull request. With
-- @DFREVIEW_EXAMPLE_LISTS@ set, the examples in @fund/@ are read instead, for
-- a run that is not a review of a real grant.
module Dfreview.People
  ( parseReviewers
  , sigDirectoryPath
  , parseTagging
  , parseGrants
  , loadFundLists
  , listsFile
  , isReviewer
  , isTeamStaff
  , hasRole
  , sameOrg
  , isReviewerFrom
  , capacity
  , tagsFor
  ) where

import Control.Applicative ((<|>))
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.Char (isAlphaNum)
import Data.Either (lefts)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.IO qualified as TIO
import Data.Yaml qualified as Yaml
import Dfreview.Config (Root, fundRepo, rootFile)
import Dfreview.GitHub (GhError (..), GitHub (..), describeError, ghRaw)
import Dfreview.People.Lists qualified as L
import Dfreview.People.Org qualified as Org
import Dfreview.People.Sig (rosterRows)
import Dfreview.People.Sig qualified as S
import Dfreview.Regex (compileRegex, matches, regexI)
import Dfreview.Types.People
import System.Directory (doesFileExist)
import System.Environment (lookupEnv)

-- | @reviewers.yml@, with the text of the SIG directory when the file includes it.
parseReviewers :: Text -> Maybe Text -> Either Text People
parseReviewers yaml sigDirectory = do
  file <- decodeYaml "reviewers.yml" yaml
  roster <- case (L.reviewersIncludeSig file, sigDirectory) of
    (Nothing, _) -> Right []
    (Just path, Just md) -> checkSigPath path *> Right (rosterRows md)
    (Just path, Nothing) -> Left ("reviewers.yml includes " <> path <> "; pass its text")
  entries <- traverse checkEntry (L.reviewersEntries file)
  excluded <- traverse checkLogin (L.reviewersExclude file)
  teamFields <- teamFieldsOf (map snd entries)
  pure (buildPeople (map (first roleOf) entries) teamFields excluded (L.reviewersTeams file) roster)
  where
    checkEntry (role, entry) = do
      _ <- checkLogin (L.entryLogin entry)
      pure (role, entry)
    checkLogin login
      | isLogin login = Right login
      | otherwise = Left ("reviewers.yml: not a GitHub login: " <> login)
    checkSigPath path
      | sigDirectoryPathOk path = Right ()
      | otherwise = Left ("reviewers.yml: " <> path <> " is not a path in the Fund repository")

-- | The path, in the Fund's repository, of the SIG directory that
-- reviewers.yml includes, when it includes one. A text that is not valid
-- YAML includes none, and 'parseReviewers' refuses it.
sigDirectoryPath :: Text -> Maybe Text
sigDirectoryPath yaml = either (const Nothing) L.reviewersIncludeSig (decodeYaml "reviewers.yml" yaml)

-- | Whether a relative path of the Fund repository may hold the SIG
-- directory: a Markdown file that does not climb out of the repository.
sigDirectoryPathOk :: Text -> Bool
sigDirectoryPathOk path =
  T.isSuffixOf ".md" path
    && not (T.isInfixOf ".." path)
    && T.all okChar path
    && not (T.null path)
  where
    okChar c = isAlphaNum c || c `elem` ['.', '/', '-', '_']

-- | Whether a text is a GitHub login: letters, digits and hyphens.
isLogin :: Text -> Bool
isLogin text = not (T.null text) && T.all isLoginChar text

isLoginChar :: Char -> Bool
isLoginChar c = isAlphaNum c || c == '-'

-- | The role a group of reviewers.yml stands for.
roleOf :: L.RoleTag -> Role
roleOf = \case
  L.RoleSig -> Sig
  L.RoleFoundation -> Foundation
  L.RoleDigitalAsset -> DigitalAsset
  L.RoleCommittee -> Committee

-- | The team each login's entries name in their team field, by login in
-- lower case. A login whose entries name two teams is refused.
teamFieldsOf :: [L.Entry] -> Either Text (Map Text L.TeamFlag)
teamFieldsOf entries = Map.traverseWithKey oneTeam named
  where
    named = Map.fromListWith Set.union [(T.toLower (L.entryLogin entry), Set.singleton flag) | entry <- entries, Just flag <- [L.entryTeam entry]]
    oneTeam login flags = case Set.toList flags of
      [flag] -> Right flag
      _ -> Left ("reviewers.yml: " <> login <> " has two teams")

-- | The listed reviewers: the entries of reviewers.yml, then the rows of
-- the SIG directory, which all carry role sig. A login on the exclude list
-- is not listed. A person's team is the one their team field names, else
-- the team of an organization any of their entries or rows gives.
buildPeople :: [(Role, L.Entry)] -> Map Text L.TeamFlag -> [Text] -> Map L.TeamFlag [Text] -> [S.RosterRow] -> People
buildPeople entries teamFields excluded teams roster =
  People
    { peopleByLogin =
        Map.mapWithKey withTeamField (Map.filterWithKey (\login _ -> not (Set.member login excludedSet)) byLogin)
    }
  where
    excludedSet = Set.fromList (map T.toLower excluded)
    byLogin = foldl' addEntry (foldl' addRoster Map.empty roster) entries
    addRoster acc row =
      Map.insertWith merge (T.toLower (S.rowLogin row)) person acc
      where
        person =
          Person
            { personLogin = S.rowLogin row
            , personName = S.rowName row
            , personRoles = [Sig]
            , personOrgs = maybeToList (S.rowOrg row)
            , personTeam = teamOfOrgs teams (maybeToList (S.rowOrg row))
            }
    merge new old =
      Person
        { personLogin = personLogin old
        , personName = personName new <|> personName old
        , personRoles = personRoles old <> filter (`notElem` personRoles old) (personRoles new)
        , personOrgs = addOrgs (personOrgs new) (personOrgs old)
        , personTeam = personTeam new <|> personTeam old
        }
    addEntry acc (role, entry) =
      Map.insertWith merge (T.toLower (L.entryLogin entry)) person acc
      where
        person =
          Person
            { personLogin = L.entryLogin entry
            , personName = Nothing
            , personRoles = [role]
            , personOrgs = maybeToList (L.entryOrg entry)
            , personTeam = teamOfOrgs teams (maybeToList (L.entryOrg entry))
            }
    addOrgs more onto = onto <> [o | o <- more, not (any (sameOrg o) onto)]
    withTeamField login person = person{personTeam = (Map.lookup login teamFields >>= teamFlag) <|> personTeam person}

-- | The team of a person whose organizations are one of the two teams': the
-- teams map of reviewers.yml, read with 'sameOrg'.
teamOfOrgs :: Map L.TeamFlag [Text] -> [Text] -> Maybe Team
teamOfOrgs teams orgs =
  case [(team, names) | (flag, names) <- Map.toList teams, Just team <- [teamFlag flag], any (\o -> any (sameOrg o) names) orgs] of
    ((team, _) : _) -> Just team
    [] -> Nothing

-- | The team a @team:@ value names.
teamFlag :: L.TeamFlag -> Maybe Team
teamFlag = \case
  L.FlagFtp -> Just Ftp
  L.FlagObsidian -> Just Obsidian

-- | The tagging list: the only people, besides the milestone's champion,
-- whom the bot may tag. The topic patterns are checked by
-- 'loadFundLists', since a pattern can only be compiled in 'IO'.
parseTagging :: Text -> Either Text Tagging
parseTagging yaml = do
  file <- decodeYaml "tagging.yml" yaml
  unless (L.taggingMaxTags file >= 1 && L.taggingMaxTags file <= 3) $
    Left "tagging.yml: max_tags is at least 1 and at most 3"
  pure
    Tagging
      { taggingMaxTags = L.taggingMaxTags file
      , taggingAreas = Map.map (map L.tagEntryLogin) (L.taggingAreas file)
      , taggingTopics =
          [ TagRule{tagRuleMatch = L.topicMatch topic, tagRuleLogins = map L.tagEntryLogin (L.topicTags topic)}
          | topic <- L.taggingTopics file
          ]
      , taggingNever = map T.toLower (L.taggingNever file)
      }

-- | Extra grantee logins and organizations for one grant, by its proposal PR.
parseGrants :: Text -> Either Text [Grant]
parseGrants yaml = do
  file <- decodeYaml "grantees.yml" yaml
  grants <- traverse checkGrant (L.granteesGrants file)
  unless (distinct (map L.grantEntryPr (L.granteesGrants file))) $
    Left "grantees.yml: a PR is listed twice"
  pure grants
  where
    checkGrant grant = do
      unless (L.grantEntryPr grant > 0) $ Left "grantees.yml: a grant's pr is a positive number"
      when (null (L.grantEntryLogins grant)) $ Left "grantees.yml: a grant names at least one login"
      unless (distinct (map T.toLower (L.grantEntryLogins grant))) $
        Left "grantees.yml: a grant names a login twice"
      pure
        Grant
          { grantPr = L.grantEntryPr grant
          , grantLogins = L.grantEntryLogins grant
          , grantOrgs = L.grantEntryOrgs grant
          }
    distinct xs = length xs == Set.size (Set.fromList (show <$> xs))

-- | A YAML text as the type it should name, or why it is not.
decodeYaml :: Yaml.FromJSON a => Text -> Text -> Either Text a
decodeYaml file yaml = case Yaml.decodeEither' (encodeUtf8 yaml) of
  Left why -> Left (file <> ": not valid YAML: " <> T.pack (Yaml.prettyPrintParseException why))
  Right value -> Right value

-- | The environment variable that asks for the bot's own example lists in
-- place of the Fund's. A local run and a check of the bot's own behaviour
-- both want it; a review of a real grant never does. Only the values
-- 'exampleOnValues' turn it on.
exampleListsEnv :: String
exampleListsEnv = "DFREVIEW_EXAMPLE_LISTS"

-- | The values of 'exampleListsEnv' that mean on. Anything else means off,
-- @0@ and @false@ included: a switch that reads any non-empty value as on
-- turns @DFREVIEW_EXAMPLE_LISTS=0@ into a real grant reviewed against the
-- bot's own roster, which decides who counts as a reviewer and a champion.
exampleOnValues :: [Text]
exampleOnValues = ["1", "true", "yes", "on"]

-- | The path of one list in the repository it is read from: the Fund's, under
-- @.github/dev-fund-reviewer/@, or the bot's own examples under @fund/@.
listsFile :: Bool -> Text -> FilePath
listsFile example name
  | example = "fund/" <> T.unpack name <> ".example.yml"
  | otherwise = ".github/dev-fund-reviewer/" <> T.unpack name <> ".yml"

-- | The three lists, from the default branch of the Fund's repository, or
-- from the bot's own examples under @fund/@ when @DFREVIEW_EXAMPLE_LISTS@ asks
-- for them. A list that is not there is empty, and where they came from is
-- kept, because the roster is what decides who exists.
--
-- A list that includes the SIG directory is read with it: the include names a
-- file of the same repository, its rows are most of the roster, and a list
-- whose include cannot be read is an error rather than a short roster.
loadFundLists :: Root -> GitHub -> IO (Either Text FundLists)
loadFundLists root gh = do
  asked <- lookupEnv exampleListsEnv
  let examples = case fmap (T.toLower . T.strip . T.pack) asked of
        Just value -> value `elem` exampleOnValues
        Nothing -> False
      source = if examples then ListsExamples (listsFile True "reviewers") else ListsFund
      readList name
        | not examples = ghRaw gh fundRepo "HEAD" (listsFile False name)
        | otherwise = do
            let path = rootFile root (listsFile True name)
            found <- doesFileExist path
            if found
              then Right <$> TIO.readFile path
              else pure (Left GhNotFound)
      -- A file a list names rather than one of the three, which is the SIG
      -- directory. The examples name the Fund's own, since this repository
      -- does not copy it, so an example run reads it from the Fund unless a
      -- copy sits beside the examples.
      readNamed path
        | examples = do
            let local = rootFile root ("fund/" <> T.unpack path)
            found <- doesFileExist local
            if found
              then Right <$> TIO.readFile local
              else ghRaw gh fundRepo "HEAD" (T.unpack path)
        | otherwise = ghRaw gh fundRepo "HEAD" (T.unpack path)
      -- The SIG directory reviewers.yml names, when it parses and names one.
      includeOf = either (const Nothing) sigDirectoryPath
  reviewers <- readList "reviewers"
  -- The SIG directory reviewers.yml includes, if it includes one. A path that
  -- is not one of the Fund's, or a named file that is not there, is refused
  -- here rather than read as a roster of nobody.
  sig <- case includeOf reviewers of
    Nothing -> pure (Right Nothing)
    Just path
      | not (sigDirectoryPathOk path) ->
          pure (Left ("reviewers.yml: " <> path <> " is not a path in the Fund repository"))
      | otherwise -> do
          answer <- readNamed path
          pure $ case answer of
            Right md -> Right (Just md)
            Left GhNotFound ->
              Left $
                "reviewers.yml includes "
                  <> path
                  <> ( if examples
                         then
                           ", which is neither beside the examples in fund/ nor in " <> fundRepo
                         else
                           ", which is not in " <> fundRepo
                     )
            Left why -> Left ("reviewers.yml includes " <> path <> ": " <> describeError why)
  tagging <- readList "tagging"
  grants <- readList "grantees"
  tags <- case tagging of
    Right yaml -> either (pure . Left) checkedTopics (parseTagging yaml)
    Left GhNotFound -> pure (Right noTagging)
    Left why -> pure (Left (describeError why))
  pure $ do
    people <- case reviewers of
      Right yaml -> parseReviewers yaml =<< sig
      Left GhNotFound -> Right (People Map.empty)
      Left why -> Left (describeError why)
    tagList <- tags
    grantList <- case grants of
      Right yaml -> parseGrants yaml
      Left GhNotFound -> Right []
      Left why -> Left (describeError why)
    pure
      FundLists
        { listsPeople = people
        , listsTagging = tagList
        , listsGrants = grantList
        , listsSource = source
        }
  where
    -- every topic's pattern must compile, or the list is refused
    checkedTopics found = do
      problems <- mapM (compileRegex . tagRuleMatch) (taggingTopics found)
      pure $ case lefts problems of
        (why : _) -> Left ("tagging.yml: " <> why)
        [] -> Right found

-- | Whether a login is a listed reviewer. Logins match without case.
isReviewer :: People -> Text -> Bool
isReviewer people login = Map.member (T.toLower login) (peopleByLogin people)

-- | Whether a login is staff of one of the bot's two teams: their runs and
-- marks count toward no measurement.
isTeamStaff :: People -> Text -> Bool
isTeamStaff people login = maybe False (\p -> case personTeam p of Just _ -> True; Nothing -> False) (personOf people login)

-- | Whether a listed reviewer has one role.
hasRole :: People -> Role -> Text -> Bool
hasRole people role login = maybe False (elem role . personRoles) (personOf people login)

-- | The listed reviewer a login names, when it is one.
personOf :: People -> Text -> Maybe Person
personOf people login = Map.lookup (T.toLower login) (peopleByLogin people)

-- | Whether two organization names are the same: without case, accents or a legal form.
sameOrg :: Text -> Text -> Bool
sameOrg = Org.sameOrg

-- | Whether a login is a listed reviewer from one of these organizations.
isReviewerFrom :: People -> [Text] -> Text -> Bool
isReviewerFrom people orgs login = maybe False (any (\org -> any (sameOrg org) orgs) . personOrgs) (personOf people login)

-- | What a login is on an issue, given the grantee logins and the grant's organizations.
capacity :: People -> [Text] -> [Text] -> Text -> Capacity
capacity people granteeLogins grantOrgs login
  | isGrantee = AsGrantee
  | isReviewer people login = AsReviewer
  | otherwise = AsOther
  where
    isGrantee =
      Set.member (T.toLower login) (Set.fromList (map T.toLower granteeLogins))
        || isReviewerFrom people grantOrgs login

-- | The logins to tag for heads-ups: tagging list, the proposal's areas, the texts of the criteria with a heads-up.
tagsFor :: Tagging -> [Text] -> [Text] -> [Text]
tagsFor tagging areas texts =
  take (taggingMaxTags tagging) (foldl' addLogins [] (areaLogins <> topicLogins))
  where
    areaLogins = concatMap (\area -> fromMaybe [] (Map.lookup (T.toLower area) (taggingAreas tagging))) areas
    topicLogins = concatMap topicLoginsOf (taggingTopics tagging)
    topicLoginsOf rule
      | any (matches (regexI (tagRuleMatch rule))) texts = tagRuleLogins rule
      | otherwise = []
    addLogins acc login
      | Set.member (T.toLower login) neverSet = acc
      | Set.member (T.toLower login) (Set.fromList (map T.toLower acc)) = acc
      | otherwise = acc <> [T.toLower login]
    neverSet = Set.fromList (taggingNever tagging)
