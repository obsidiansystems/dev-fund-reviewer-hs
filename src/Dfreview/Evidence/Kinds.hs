-- | What the milestone delivers, read from the words of its criteria and
-- its report: the checklist asks only the items of the kinds the
-- milestone names. A word a negation stands before ("has not yet been
-- audited") types nothing, nor does "production" said of other teams'
-- use, and the kinds a criterion can only be by its own words — an
-- audit, adoption, a period of upkeep, a performance run — are read from
-- the first clause of each item alone, so a remark after the semicolon
-- types no milestone.
module Dfreview.Evidence.Kinds (milestoneKinds, leadOf, ownProduction) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (fundRepo)
import Dfreview.Evidence.Checklist.Words (Kind (..))
import Dfreview.Regex (Regex, located, matches, regex, regexI, replaceAll)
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

-- | A negation up to three words before the word, also as "hasn't" and
-- "isn't", or "non" joined to it: a kind of work the criteria say they do
-- not do is not delivered.
negation :: Regex
negation = regexI "(?:\\b(?:not|cannot|no|never|without|nor|\\w+n['\8217]t)\\b(?:[\\s-]+[\\w']+){0,3}?|\\bnon)[\\s-]*$"

-- | Whether the pattern is said somewhere in the text with no negation
-- right before it, in the 60 characters before the match on its line.
saidIn :: Regex -> Text -> Bool
saidIn pattern text = any open (located pattern text)
  where
    open (at, _, _) = not (matches negation (T.takeWhileEnd (/= '\n') (T.takeEnd 60 (T.take at text))))

-- | An item's first clause: its words up to the first semicolon or
-- sentence end, with the names in backticks read as words, so "Error
-- taxonomy; ... low traffic" is no usage criterion.
leadOf :: Text -> Text
leadOf item = T.strip (T.unwords (T.words (T.takeWhile clause (T.filter (/= '`') item))))
  where
    clause c = c /= ';' && c `notElem` (".!?" :: String)

-- | The text with "production" left out where it is said of other teams'
-- use, which deploys nothing of the delivery itself.
ownProduction :: Text -> Text
ownProduction = replaceAll othersInProduction "${1}use"

-- | "production" said of other teams' use, with the words before it as
-- the first group: their use and "in" in one clause ("at least 5
-- Featured Apps using the SDK in production"), or "used in" with "by"
-- after it ("used in production by three teams"), unless the grantee's
-- own use follows ("by our own app").
othersInProduction :: Regex
othersInProduction =
  regexI ("(\\bused in (?=production by\\b(?! (?:our|its own)\\b))|" <> othersUse <> "(?:(?!" <> otherClause <> ")[^.;\\n]){0,60}?\\bin )production\\b")

-- | Users of the work other than the grantee, and their use of it: a
-- count of users, or users that are independent, external or
-- third-party, or other users where they open the sentence ("Other teams
-- run it", not "the dashboard and other apps run").
othersUse :: Text
othersUse =
  "(?:\\b(?:(?:\\d+|one|two|three|four|five|six|seven|eight|nine|ten)\\+?|independent|external|third[- ]party)"
    <> "|(?:^|[.;!?:])[\\s*_-]*other)\\s+(?:[\\w-]+\\s+){0,2}?"
    <> "(?:adopters?|evaluators?|users?|teams?|projects?|companies|organi[sz]ations?|validators?"
    <> "|featured apps?|apps?|dapps?|applications?|integrators?|customers?|partners?)\\s+(?:[\\w-]+\\s+){0,2}?"
    <> "(?:use|uses|used|using|adopt\\w*|run\\w*|integrat\\w*|build\\w*|built|deploy\\w*|onboard\\w*|confirm\\w*|have|has)\\b"

-- | Another clause after other teams' use, which says something of its
-- own: a comma, "which", or "and" or "but" with a subject and a verb
-- ("... and the dashboard runs in production").
otherClause :: Text
otherClause =
  ",|\\bwhich\\b|\\b(?:and|but)\\s+(?:the|a|an|our|its|their|this|these|those|we|it|they)\\s+(?:[\\w-]{1,40}\\s+){0,3}?"
    <> "(?:runs?|is|are|was|were|has|have|had|serves?|operates?|stays?|remains?|goes|went|lives?)\\b"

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
-- clause, and 'Deployed' is not read from other teams' use in
-- production. The report adds 'Code' when it names a package version and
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
      , any (saidIn (kindPattern kind)) (textsOf kind)
      ]
    textsOf kind
      | kind == Deployed = map ownProduction criteria
      | kind `elem` leadKinds = map leadOf criteria
      | otherwise = criteria
    fromReport =
      [Code | namesPackage report] <> [Integration | pullIntoOther report delivered]
