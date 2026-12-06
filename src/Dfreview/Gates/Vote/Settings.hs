-- | The vote gate's settings, read from its entry of the gate list.
--
-- The committee writes the vote app, its labels, its comment headings, the
-- words that close a vote, and the patterns of its terms and opener beside
-- the gate's id. This module turns them into 'VoteSettings' with every
-- pattern compiled once; a pattern that is not a regular expression says
-- why, and the gate reports unknown rather than guessing.
module Dfreview.Gates.Vote.Settings
  ( compileVoteSettings
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Gates.Config (GateEntry (..), entryKeys, textAt, textListAt, textMapAt)
import Dfreview.Gates.Vote.Types (VoteSettings (..))
import Dfreview.Regex (compileRegex)
import Dfreview.Types.Gate (Level (..))

-- | Read the gate's settings from its entry, with a default for each one
-- the entry leaves out. A pattern that is not a regular expression says
-- why.
compileVoteSettings :: GateEntry -> IO (Either Text VoteSettings)
compileVoteSettings entry = case entryKeys (gateEntrySettings entry) of
  Left why -> pure (Left why)
  Right keys -> do
    let sourceOf name fallback = case textAt name keys of
          Right (Just source) -> source
          _ -> fallback
    termsOr <- compile "terms_regex" (sourceOf "terms_regex" defaultTerms)
    openerOr <- compile "opener_regex" (sourceOf "opener_regex" defaultOpener)
    let inFavorSources = case textListAt "in_favor_regexes" keys of
          Right (Just patterns) -> patterns
          _ -> defaultInFavor
    inFavorList <- mapM (compile "in_favor_regexes") inFavorSources
    pure $ do
      app <- textAt "app" keys
      labels <- textMapAt "labels" keys
      headings <- textMapAt "headings" keys
      results <- textMapAt "results" keys
      levelWords <- textMapAt "levels" keys
      alsoFlag <- textListAt "also_flag" keys
      termsRe <- termsOr
      openerRe <- openerOr
      inFavorRes <- sequence inFavorList
      levelTable <- mapM levelOfText (fromMap defaultLevels levelWords)
      pure
        VoteSettings
          { voteApp = fromMaybe "git-vote[bot]" app
          , voteLabels = fromMap defaultLabels labels
          , voteHeadings = fromMap defaultHeadings headings
          , voteResults = fromMap defaultResults results
          , voteTerms = termsRe
          , voteOpener = openerRe
          , voteInFavor = inFavorRes
          , voteLevels = levelTable
          , voteAlsoFlag = fromList defaultAlsoFlag alsoFlag
          }
  where
    compile what source = do
      outcome <- compileRegex source
      pure (either (Left . (\why -> "the setting " <> what <> " is not a regular expression: " <> why)) Right outcome)

-- | A level the level table names: pass, flag or unknown.
levelOfText :: Text -> Either Text Level
levelOfText word = case T.toLower (T.strip word) of
  "pass" -> Right GatePass
  "flag" -> Right GateFlag
  "unknown" -> Right GateUnknown
  other -> Left ("\"" <> other <> "\" is not a level: the levels are pass, flag and unknown")

fromList :: [Text] -> Maybe [Text] -> [Text]
fromList d = fromMaybe d

fromMap :: Map Text Text -> Maybe (Map Text Text) -> Map Text Text
fromMap d = fromMaybe d

defaultLabels :: Map Text Text
defaultLabels =
  Map.fromList [("any", "gitvote"), ("open", "gitvote/open"), ("closed", "gitvote/closed"), ("passed", "gitvote/passed"), ("failed", "gitvote/failed")]

defaultHeadings :: Map Text Text
defaultHeadings =
  Map.fromList
    [ ("created", "## Vote created")
    , ("status", "## Vote status")
    , ("closed", "## Vote closed")
    , ("cancelled", "## Vote cancelled")
    ]

defaultResults :: Map Text Text
defaultResults = Map.fromList [("passed", "The vote **passed**"), ("failed", "The vote **did not pass**")]

defaultTerms :: Text
defaultTerms = "The vote will be open for `(?<duration>[^`]+)`\\. It will pass if at least `(?<threshold>\\d+)%`"

defaultOpener :: Text
defaultOpener = "\\*\\*@(?<login>[^*\\s]+)\\*\\* has called for a vote"

defaultInFavor :: [Text]
defaultInFavor =
  [ "In favor: `(?<pct>\\d+(?:\\.\\d+)?)%`"
  , "`(?<pct>\\d+(?:\\.\\d+)?)%` of the users with binding votes? (?:are|were) in favor"
  ]

defaultLevels :: Map Text Text
defaultLevels =
  Map.fromList
    [ ("none", "pass")
    , ("open", "flag")
    , ("passed", "pass")
    , ("failed", "flag")
    , ("closed", "unknown")
    , ("cancelled", "pass")
    ]

defaultAlsoFlag :: [Text]
defaultAlsoFlag = ["opened_before_delivery_report", "labels_disagree_with_comments", "open_on_proposal_pr"]
