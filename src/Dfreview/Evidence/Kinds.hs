-- | What the milestone delivers, read from the words of its criteria and
-- its report: the checklist asks only the items of the kinds the
-- milestone names. A word a negation stands before ("has not yet been
-- audited") types nothing, nor does "production" said of other teams'
-- use or an audit of the team's own ("internal security audit"), and the
-- kinds a criterion can only be by its own words — an audit, adoption, a
-- period of upkeep, a performance run — are read from the first clause of
-- each item alone, so a remark after the semicolon types no milestone. An
-- audit of the team's own brings the item on the security review whatever
-- the kinds are ('namesOwnReview').
module Dfreview.Evidence.Kinds
  ( milestoneKinds
  , saidIn
  , leadOf
  , ownProduction
  , withoutAdoption
  , negationWords
  , sharedNetworks
  , sharedNetworkPattern
  , localNetworks
  , publicOnNetwork
  , goesLive
  , ledgerStep
  , docsWords
  , auditWords
  , notInternal
  , penetrationTest
  , namesOwnReview
  , namesPackage
  , numeral
  , beforeNoun
  , ownValidators
  , userNouns
  , verbsOfUse
  , usedByCount
  , packageAtVersion
  ) where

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
          <> "|explorer|front-?end|user interface|ui|website|public (?:url|endpoint|instance|site)|"
          <> publicOnNetwork
          <> ")\\b"
      )
  Docs ->
    regexI
      ( "\\b("
          <> docsWords
          <> "|courses?|training|workshops?|research"
          <> "|whitepaper|design (?:doc\\w*|note)|specification|articles?|blog posts?)\\b"
      )
  Integration ->
    regexI "\\b(integrat\\w*|upstream|pull requests?|PRs?|CIP-?\\d+|CIPs?|contribut\\w* (?:to|into))\\b"
  Audit ->
    -- an internal audit, review or test is the team's own, which EC-14 asks about
    regexI
      ( notInternal
          <> "\\b("
          <> auditWords
          <> "|security review|"
          <> penetrationTest
          <> ")\\b"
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
      ( "\\b(local ?net|sandbox|devnet|testnet|mainnet|validators?|participants?|ledger api"
          <> "|on-?ledger|on-?chain|end[- ]to[- ]end|e2e|canton coin|parties|"
          <> ledgerStep
          <> ")\\b"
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
  goesLive
    <> "|\\blive\\s+(?:apps?|application|site|website|deployment|instance|service|demo|url"
    <> "|endpoint|version|environment|dapps?|devnet|testnet|mainnet)\\b"

-- | The words that say something is live or goes live, whatever it is.
goesLive :: Text
goesLive =
  "\\b(?:is|are|be|been|goes|go|going|went|now)\\s+live\\b|\\bgo(?:es|ing)?-live\\b"
    <> "|\\blive\\s+(?:on|at)\\b|\\blive\\s+in\\s+production\\b"

-- | An on-ledger step: submitting a command, observing or reading back a
-- transaction, querying the active contract set, allocating a party,
-- uploading a DAR or exercising a choice. A verb alone, as the query in
-- an SDK's create, query, withdraw and cancel calls, is none.
ledgerStep :: Text
ledgerStep =
  "submit\\w*\\s+(?:a\\s+|the\\s+)?commands?|(?:observ\\w*|read\\w*\\s+back)\\s+(?:a\\s+|the\\s+)?transactions?"
    <> "|quer\\w*\\s+(?:the\\s+)?(?:acs|active\\s+contract\\s+set)|allocat\\w*\\s+(?:a\\s+|the\\s+)?part(?:y|ies)"
    <> "|upload\\w*\\s+(?:a\\s+|the\\s+)?dars?|exercis\\w*\\s+(?:a\\s+|the\\s+)?choices?"

-- | The words for a delivery's docs.
docsWords :: Text
docsWords = "documentation|docs|guides?|tutorials?|readmes?"

-- | Before a word for an audit: it is no internal one, which is the team's
-- own, unless an external one is named with it, as in "external and internal
-- audits".
notInternal :: Text
notInternal = "(?<!(?<!\\bexternal and )\\binternal |(?<!\\bexternal and )\\binternal security )"

-- | The words for an audit and an auditor, but not where they name a
-- feature of the delivery, as in an audit trail or an auditor's key.
auditWords :: Text
auditWords =
  "audit(?:s|ed)?(?![\\s-]+(?:trails?|logs?|logging|views?|metadata|records?|references?"
    <> "|events?|entries|history|pipelines?|attestations?|schemas?|status(?:es)?|badges?)\\b)"
    <> "|auditors?(?![\\s-]+(?:identit(?:y|ies)|signatures?|keys?|onboarding)\\b)"

-- | The words for a penetration test.
penetrationTest :: Text
penetrationTest = "penetration test\\w*|pen-?test\\w*"

-- | Whether the text asks by name for a review that a team can do itself:
-- an internal audit, an internal security review or a penetration test. The
-- word audit alone names none, and neither does an audit trail, also an
-- internal one.
namesOwnReview :: Text -> Bool
namesOwnReview = saidIn ownReview
  where
    ownReview = regexI ("\\b(?:internal (?:(?:security )?(?:" <> auditWords <> ")|security reviews?)|" <> penetrationTest <> ")\\b")

-- | A negation up to three words before the word, also as "hasn't" and
-- "isn't", or "non" joined to it: a kind of work the criteria say they do
-- not do is not delivered.
negation :: Regex
negation = regexI ("(?:\\b(?:" <> negationWords <> ")\\b(?:[\\s-]+[\\w']+){0,3}?|\\bnon)[\\s-]*$")

-- | The words of a negation, "hasn't" and "isn't" among them.
negationWords :: Text
negationWords = "not|cannot|no|never|without|nor|\\w+n['\8217]t"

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
-- the first group: the users and "in" in one clause ("at least 5
-- Featured Apps using the SDK in production"), or "used in" with "by"
-- after it ("used in production by three teams"), unless the grantee's
-- own use follows ("by our own app").
othersInProduction :: Regex
othersInProduction =
  regexI ("(\\bused in (?=" <> productionByOthers <> ")|" <> othersUseIn <> ")production\\b")

-- | "production by" others than the grantee, as after "used in": "used in
-- production by three teams" or "used in production on MainNet by three
-- teams", not "by our own app".
productionByOthers :: Text
productionByOthers = "production (?:on (?:canton )?" <> sharedNetworks <> " )?by\\b(?! (?:our|its own)\\b)"

-- | Others' use of the work with the words after it in one clause, or the
-- users alone ("3 Featured Apps in production"), up to the "in" that
-- stands before "production".
othersUseIn :: Text
othersUseIn = "(?:" <> othersUse <> "(?:(?!" <> otherClause <> ")[^.;\\n]){0,60}?\\b|" <> otherUsers <> ")in "

-- | Users of the work other than the grantee, and their use of it.
othersUse :: Text
othersUse = otherUsers <> "(?:[\\w-]+\\s+){0,2}?" <> theirUse

-- | Users of the work other than the grantee: a count of users, or users
-- that are independent, external or third-party, or other users where
-- they open the sentence ("Other teams run it", not "the dashboard and
-- other apps run").
otherUsers :: Text
otherUsers =
  "(?:\\b(?:"
    <> numeral
    <> "\\+?|independent|external|third[- ]party)"
    <> "|(?:^|[.;!?:])[\\s*_-]*other)\\s+"
    <> beforeNoun
    <> userNouns
    <> "\\s+"

-- | Up to two words before the noun for the users, as in "7 external
-- projects"; none that calls them the delivery's own samples, as in "two
-- demo apps".
beforeNoun :: Text
beforeNoun = "(?:(?!" <> ownSamples <> ")[\\w-]+\\s+){0,2}?"

-- | The delivery's own validators, after their number: those that run or
-- deploy the work on a network for tests ("2 validators run the bridge on
-- TestNet"), not those called external or a partner's.
ownValidators :: Text
ownValidators = "validators?\\s+(?:run|deploy|have\\b|has\\b).{0,60}\\bon (?:a |the )?(?:canton )?(?:local ?net|devnet|testnet)\\b"

-- | The words for the delivery's own samples and examples, which are no
-- users of it.
ownSamples :: Text
ownSamples = "(?:examples?|samples?|reference|demo)\\b"

-- | The nouns for those who use the work: people, teams, apps,
-- validators, or two of them joined by a slash ("projects/teams").
userNouns :: Text
userNouns = noun <> "(?:/" <> noun <> ")?"
  where
    noun =
      "(?:adopters?|evaluators?|users?|teams?|projects?|compan(?:y|ies)|organi[sz]ations?|validators?"
        <> "|featured apps?|apps?|dapps?|applications?|integrators?|customers?|partners?)"

-- | A count, in figures or in words up to ten.
numeral :: Text
numeral = "(?:\\d+|one|two|three|four|five|six|seven|eight|nine|ten)"

-- | Their use of the work.
theirUse :: Text
theirUse = "(?:" <> verbsOfUse <> "|used|build\\w*|built)\\b"

-- | The verbs of using the work, which a count of its users reads too;
-- without "built", since "three apps built with the SDK" may be the
-- delivery's own.
verbsOfUse :: Text
verbsOfUse = "uses?|using|adopt\\w*|run\\w*|integrat\\w*|deploy\\w*|onboard\\w*|confirm\\w*|have|has"

-- | Use of the work by a count of users: "used by at least 3 teams",
-- "used in production by five apps", "adopted by 3 validators"; not by
-- the delivery's own samples.
usedByCount :: Text
usedByCount =
  "\\b(?:used(?: in production(?: on (?:canton )?"
    <> sharedNetworks
    <> ")?)?|adopt(?:ed|ion)) by (?:(?:at least|more than|over) )?"
    <> numeral
    <> "\\b(?!\\+?\\s+(?:of (?:our|its|the|their) )?(?:[\\w-]+\\s+)?"
    <> ownSamples
    <> ")"

-- | The text without the clauses that say others use the work, each from
-- where it starts to the end of its sentence or line, a semicolon or
-- another clause. A network such a clause names is where others use the
-- work, not where the delivery's own steps run: "at least 5 Featured Apps
-- use the SDK on MainNet" names no network of the delivery.
withoutAdoption :: Text -> Text
withoutAdoption = replaceAll adoptionClause ""

-- | A clause that says others use the work: other users with their use
-- or "in production" right after them, or with their use and "in
-- production" a few words on; adoption by someone; use in production by
-- others than the grantee; use by such users or a count; adopters
-- confirming; or a network named as where adoption is counted ("MainNet
-- adoption", "usage on TestNet"). A network between the users and their
-- use stays the delivery's own: "2 validators on TestNet running the
-- bridge". The delivery's own validators are no other users.
adoptionClause :: Regex
adoptionClause =
  regexI
    ( "(?!\\b"
        <> numeral
        <> "\\+?\\s+"
        <> ownValidators
        <> ")(?:"
        <> T.intercalate "|" starts
        <> ")(?:(?!\\.(?:\\s|$)|"
        <> otherClause
        <> ")[^;\\n])*"
    )
  where
    starts =
      [ otherUsers <> theirUse
      , othersUseIn <> "production\\b"
      , "\\badopt(?:ed|ion) by\\b"
      , "\\bused in " <> productionByOthers
      , "\\bused by " <> otherUsers
      , usedByCount
      , "\\b(?:adopters?|evaluators?) (?:confirm|comment|post)\\w*"
      , "\\b" <> sharedNetworks <> "\\s+(?:adoptions?|adopters?|usage)\\b"
      , "\\b(?:adoptions?|adopters?|usage)\\s+(?:on|in)\\s+(?:canton\\s+)?" <> sharedNetworks <> "\\b"
      ]

-- | The networks that others can reach, on which a deployment or use of
-- the work can be looked up.
sharedNetworks :: Text
sharedNetworks = "(?:devnet|testnet|mainnet)"

-- | One of 'sharedNetworks' by its name.
sharedNetworkPattern :: Regex
sharedNetworkPattern = regexI ("\\b" <> sharedNetworks <> "\\b")

-- | The networks that a team starts itself.
localNetworks :: Text
localNetworks = "(?:local ?net|cn-quickstart|sandbox)"

-- | A public deployment that names its network, as in "a public testnet
-- deployment"; not "MainNet deployment" alone, which also says that a new
-- version of the network, or an adopter's app, reaches it, and not one that
-- the work is tested on or against.
publicOnNetwork :: Text
publicOnNetwork =
  "(?<!against |against a |against the |tested on a |tested on the |pass on a |pass on the |tests run on a |tests run on the )public "
    <> sharedNetworks
    <> " (?:deployment|instance)"

-- | Another clause after other teams' use, which says something of its
-- own: a comma, "which", or "and" or "but" with a subject and a verb
-- ("... and the dashboard runs in production").
otherClause :: Text
otherClause =
  ",|\\bwhich\\b|\\b(?:and|but)\\s+(?:the|a|an|our|its|their|this|these|those|we|it|they)\\s+(?:[\\w-]{1,40}\\s+){0,3}?"
    <> "(?:runs?|is|are|was|were|has|have|had|serves?|operates?|stays?|remains?|goes|went|lives?)\\b"

-- | Whether the text names a package version, which makes the delivery
-- code however the words read.
namesPackage :: Text -> Bool
namesPackage = matches packageInBackticks
  where
    packageInBackticks = regex packageAtVersion

-- | A package at a version in backticks, its name with an npm scope or
-- without one: @acme-core\@1.2.3@, @\@acme\/core\@1.2.3@.
packageAtVersion :: Text
packageAtVersion = "`(?:@[\\w.-]+/)?[\\w.-]+@\\d+\\.\\d+\\.\\d+[\\w.-]*`"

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
