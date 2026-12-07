-- | What the milestone delivers, read from the words of its criteria and
-- its report: the checklist asks only the items of the kinds the
-- milestone names. A word a negation stands before ("has not yet been
-- audited") types nothing, and the kinds a criterion can only be by its
-- own words — an audit, adoption, a period of upkeep, a performance run —
-- are read from the first clause of each item alone, so a remark after
-- the semicolon types no milestone.
module Dfreview.Evidence.Kinds (milestoneKinds, leadOf) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Evidence.Checklist.Words (Kind (..))
import Dfreview.Regex (Regex, matches, regex, regexI)
import Dfreview.Regex qualified as R

-- | The words of each kind. The patterns are the policy, kept as data: a
-- kind is of the milestone when one of its words is said with no negation
-- before it.
kindPattern :: Kind -> Regex
kindPattern = \case
  Code ->
    regexI
      ( "\\b(sdks?|librar(?:y|ies)|packages?|crates?|modules?|cli|apis?|client|server|daml"
          <> "|smart contracts?|templates?|implement\\w*|source code|codebase|repositor(?:y|ies)"
          <> "|tests?|plugins?|extensions?|tool(?:s|ing|kit)?|bindings?|wrappers?|npm|cargo|pypi)\\b"
      )
  Deployed ->
    regexI
      ( liveWord
          <> "|\\b(deployed|deployment of|hosted|production|web ?apps?|dapps?|portal|dashboard"
          <> "|explorer|front-?end|user interface|ui|website|public (?:url|endpoint|instance|site))\\b"
      )
  Docs ->
    regexI
      ( "\\b(documentation|docs|guides?|tutorials?|readme|courses?|training|workshops?|research"
          <> "|whitepaper|design (?:doc\\w*|note)|specification|articles?|blog posts?)\\b"
      )
  Integration ->
    regexI "\\b(integrat\\w*|upstream|pull requests?|PRs?|CIP-?\\d+|CIPs?|contribut\\w* (?:to|into))\\b"
  Audit ->
    regexI
      ( "\\b(audit(?:s|ed)?(?![\\s-]+(?:trails?|logs?|logging|views?|metadata|records?|references?"
          <> "|events?|entries|history|pipelines?|attestations?|schemas?|status(?:es)?|badges?)\\b)"
          <> "|auditors?(?![\\s-]+(?:identit(?:y|ies)|signatures?|keys?|onboarding)\\b)"
          <> "|security review|penetration test\\w*|pen-?test\\w*|threat model\\w*)\\b"
      )
  Usage ->
    regexI
      ( "\\b(adopt\\w*|usage (?:numbers?|metrics?)|real usage|active users|featured apps?"
          <> "|evaluators?|monthly active|used by"
          <> "|usage by (?:\\w+[ \\t]+)?(?:users|teams|companies|customers|adopters|apps|projects"
          <> "|organi[sz]ations|integrators|developers|institutions)"
          <> "|\\d[\\d,+]*\\s+(?:[\\w-]+\\s+)?(?:users|customers|teams|validators|integrators"
          <> "|downloads|installs|transactions))\\b"
      )
  Node ->
    regexI
      ( "\\b(localnet|sandbox|devnet|testnet|mainnet|validators?|participants?|ledger api"
          <> "|on-?ledger|on-?chain|end[- ]to[- ]end|e2e|canton coin|parties)\\b"
      )
  Maintenance ->
    regexI
      ( "\\b(maintenance|maintain(?:s|ed|ing)?(?=[^.;\\n]{0,80}?\\b(?:for|over|during|through"
          <> "|throughout|until)\\s+(?:at least\\s+)?(?:\\d+|one|two|three|four|six|twelve"
          <> "|the|a|an)\\b)|sla|uptime|support period|security patch\\w*"
          <> "|dependency (?:updates?|upgrades?|bumps?))\\b"
      )
  Performance ->
    regexI
      ( "\\b(performance (?:tests?|testing|runs?|benchmarks?|measurements?|targets?)|benchmark\\w*"
          <> "|throughput|latency|tps|load test\\w*|stress test\\w*|capacity)\\b"
      )

-- | The delivery itself is live, as "a live demo"; not live tests, live
-- balances or live ledger events.
liveWord :: Text
liveWord =
  "\\b(?:is|are|be|been|goes|go|going|went|now)\\s+live\\b|\\bgo(?:es|ing)?-live\\b"
    <> "|\\blive\\s+(?:on|at)\\b|\\blive\\s+in\\s+production\\b"
    <> "|\\blive\\s+(?:apps?|application|site|website|deployment|instance|service|demo|url"
    <> "|endpoint|version|environment|dapps?|devnet|testnet|mainnet)\\b"

-- | A negation up to three words before the word, or "non" joined to it:
-- a kind of work the criteria say they do not do is not delivered.
negation :: Regex
negation = regexI "(?:\\b(?:not|cannot|no|never|without|nor)\\b(?:[\\s-]+[\\w']+){0,3}?|\\bnon)[\\s-]*$"

-- | Whether the pattern is said somewhere in the text with no negation
-- right before it, back to the start of the line or sentence.
saidIn :: Regex -> Text -> Bool
saidIn pattern text = any clear (T.lines text)
  where
    clear line = any open (T.inits line)
    open prefix = matches pattern (lastWord prefix) && not (matches negation (sentenceTail prefix))
    -- the words of the prefix, which a hit at its end must begin in
    lastWord = T.takeEnd 60
    -- the words before those, which may hold the negation
    sentenceTail = T.takeEnd 60 . T.dropEnd 60

-- | An item's first clause: its words up to the first semicolon or
-- sentence end, with the names in backticks read as words, so "Error
-- taxonomy; ... low traffic" is no usage criterion.
leadOf :: Text -> Text
leadOf item = T.strip (T.unwords (T.words (T.takeWhile clause (T.filter (/= '`') item))))
  where
    clause c = c /= ';' && c `notElem` (".!?" :: String)

-- | Whether the criteria name a package version, which makes the delivery
-- code however the words read.
namesPackage :: Text -> Bool
namesPackage = matches packageInBackticks
  where
    packageInBackticks = regex "`[\\w.-]+@\\d+\\.\\d+\\.\\d+[\\w.-]*`"

-- | The groups of every match that captured anything.
groupsOf :: Regex -> Text -> [[Text]]
groupsOf pattern text = filter (any (not . T.null)) (R.allCaptures pattern text)

-- | The repositories a pull request of the report is into.
pullTargets :: Text -> [Text]
pullTargets report = [owner <> "/" <> name | [owner, name] <- groupsOf pullPattern report]
  where
    pullPattern = regex "github\\.com/([\\w.-]+)/([\\w.-]+)/pull/\\d+"

-- | A pull request into a repository that is not delivered and not the
-- Fund's own: the milestone contributes upstream, whatever its words say.
pullIntoOther :: Text -> [Text] -> Bool
pullIntoOther report delivered =
  any other (pullTargets report)
  where
    other repo = T.toLower repo `notElem` map T.toLower delivered && T.toLower repo /= fundRepo

-- | The kinds a milestone is of, from the words of the criteria and the
-- report, and from what the report delivers. The criteria are one text
-- each, so a criterion of its own can carry a kind alone; the kinds a
-- criterion can only be by its own words — 'Audit', 'Usage',
-- 'Maintenance' and 'Performance' — are read from each item's first
-- clause. The report adds 'Code' when it names a package version and
-- 'Integration' when it links a pull request into another repository.
milestoneKinds :: [Text] -> Text -> [Text] -> Set Kind
milestoneKinds criteria report delivered =
  Set.fromList (fromCriteria <> fromReport)
  where
    -- the kinds read only from each item's first clause, so a remark
    -- after the semicolon types no milestone
    leadKinds = [Audit, Usage, Maintenance, Performance]
    fromCriteria =
      [ kind
      | kind <- [minBound .. maxBound]
      , let texts = if kind `elem` leadKinds then map leadOf criteria else criteria
      , any (saidIn (kindPattern kind)) texts
      ]
    fromReport =
      [Code | namesPackage report] <> [Integration | pullIntoOther report delivered]
