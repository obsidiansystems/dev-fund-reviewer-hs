-- | The dependencies gate's settings, read from its entry of the gate list.
--
-- The committee writes the checks, the prior-milestone patterns, the
-- accepted labels and the PR-link patterns beside the gate's id. This
-- module turns them into 'DepsSettings', with every pattern compiled once;
-- a pattern that is not a regular expression says why, and the gate reports
-- unknown rather than guessing.
module Dfreview.Gates.Deps.Settings
  ( compileDepsSettings

    -- * The defaults, for the gate list's readers and for tests
  , defaultPriors
  , defaultIgnore
  , defaultPrLink
  , defaultCriterion
  ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Dfreview.Gates.Config (GateEntry (..), entryKeys, intAt, textAt, textListAt)
import Dfreview.Gates.Deps.Types (DepsSettings (..))
import Dfreview.Regex (compileRegex)

-- | Read the gate's settings, compiling its patterns. A pattern that is
-- not a regular expression says why.
compileDepsSettings :: GateEntry -> IO (Either Text DepsSettings)
compileDepsSettings entry = case entryKeys (gateEntrySettings entry) of
  Left why -> pure (Left why)
  Right keys -> do
    let sourceOf name fallback = case textAt name keys of
          Right (Just source) -> source
          _ -> fallback
    let patternSources = case textListAt "prior_milestone_patterns" keys of
          Right (Just patterns) -> patterns
          _ -> defaultPriors
    patterns <- mapM (compile "prior_milestone_patterns") patternSources
    ignoreOr <- compile "ignore_line_regex" (sourceOf "ignore_line_regex" defaultIgnore)
    linkOr <- compile "pr_link_regex" (sourceOf "pr_link_regex" defaultPrLink)
    criterionOr <- compile "criterion_line_regex" (sourceOf "criterion_line_regex" defaultCriterion)
    pure $ do
      checks <- textListAt "checks" keys
      accepted <- textListAt "accepted_labels" keys
      patterns' <- sequence patterns
      ignore <- ignoreOr
      link <- linkOr
      criterion <- criterionOr
      maxLinks <- intAt "max_pr_links" keys
      pure
        DepsSettings
          { depsChecks = fromList ["proposal-pr", "open-amendments", "prior-milestones", "blocked-by", "linked-prs"] checks
          , depsPriorPatterns = patterns'
          , depsIgnoreLine = ignore
          , depsAcceptedLabels = fromList ["gitvote/passed"] accepted
          , depsPrLink = link
          , depsCriterionLine = criterion
          , depsMaxPrLinks = fromMaybe 30 maxLinks
          }
  where
    compile what source = do
      outcome <- compileRegex source
      pure (either (Left . (\why -> "the setting " <> what <> " is not a regular expression: " <> why)) Right outcome)

fromList :: [Text] -> Maybe [Text] -> [Text]
fromList d = fromMaybe d

-- | The prior-milestone patterns the checked-in gate list carries.
defaultPriors :: [Text]
defaultPriors =
  [ "prior milestone:\\**\\s*#(?<issue>\\d+)"
  , "(after|following|upon)\\s+(the\\s+)?(successful\\s+)?(acceptance|completion|approval|delivery)\\s+of\\s+(M|Milestone\\s*)(?<num>\\d+[a-z]?)"
  ]

-- | Lines that name a milestone without depending on it, about payment.
defaultIgnore :: Text
defaultIgnore = "\\b(paid|payment|payable)\\b"

-- | A PR's address in every form GitHub links: https or http, with or
-- without @www@.
defaultPrLink :: Text
defaultPrLink = "(?:https?://(?:www\\.)?|\\bwww\\.)github\\.com/(?<owner>[\\w.-]+)/(?<repo>[\\w.-]+)/pull/(?<n>\\d+)"

-- | A line about merging or upstream work, in every form of the words.
defaultCriterion :: Text
defaultCriterion = "\\b(un)?merg(e[ds]?|ing|eable)\\b|\\bupstream(ed|ing|s)?\\b"
