-- | The signals that apply to particular kinds of milestone: steps that
-- need a node, deployments, wallets, recordings, docs and upstream pull
-- requests.
module Dfreview.Evidence.Signals.Kinds
  ( nodeSteps
  , deploymentUrl
  , walletShown
  , recording
  , docsEntry
  , upstreamPrs
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Url (bareUrlPattern)
import Dfreview.Evidence.Artifacts (isWeb)
import Dfreview.Evidence.Checklist.Words (Condition (..))
import Dfreview.Evidence.Kinds (sharedNetworks)
import Dfreview.Evidence.Signals.Conditions (condition)
import Dfreview.Evidence.Signals.Facts
import Dfreview.Markdown (Heading (..), Link (..), Outline (..), Row (..), Table (..), codeSpans, links, outline, ownText)
import Dfreview.Regex (Regex, firstMatch, matches, regex, regexI, replaceAll)
import Dfreview.Text (lineRange, sentenceList)
import Dfreview.Types.Milestone (ReportComment (..))

-- | The steps that need a node: update IDs, a CI run or log tied to the
-- network words, or a deployment on a shared network. Without them, the
-- answer says the report names the network and a command only where a
-- command stands in a part tied to the node.
nodeSteps :: Facts -> Answer
nodeSteps facts
  | matches updateIdPattern text = Yes "update IDs for the steps that need a node"
  | matches ciRunPattern tied = Yes "a CI run for the steps that need a node"
  | matches runOutputPattern tied = Yes "a log for the steps that need a node"
  | any (matches sharedNetworkPattern . fst) (deploymentLinks text) = Yes "the deployment on the network"
  | Map.null (factsReadmes facts) && matches readmeWordPattern text && not namesBoth = CannotTell
  | otherwise = No noProof
  where
    text = allText facts
    tied = T.unlines (concatMap (tiedParts . ownText . reportBody) (allComments facts))
    namesNetwork = matches nodeWordPattern text
    -- the report names the network and a command itself, so a README adds neither
    namesBoth = namesNetwork && isJust (stepsIn text)
    noProof
      | not namesNetwork = "No network, steps, log or update IDs are given for the steps that need a node."
      | Just _ <- stepsIn tied = "The report names the network and a command, but no log, CI run or update IDs show that steps that need a node ran."
      | otherwise = "No log, CI run or update IDs show that steps that need a node ran."

-- | The parts of one comment that its words tie to the steps that need a
-- node: a paragraph, list item or table row that names the network, a
-- participant or the live suite, or stands under a heading that does, and
-- a code block that names them, stands under such a heading or follows
-- such a paragraph.
tiedParts :: Text -> [Text]
tiedParts comment = go "" "" (zip [1 ..] (T.lines comment))
  where
    shape = outline comment
    headings = Map.fromList [(headingLine heading, headingText heading) | heading <- outlineHeadings shape]
    codeBlocks = Map.fromList (outlineCodeBlocks shape)
    names = any (matches nodePlacePattern)
    -- the first lines of a list item, a heading, a code block and each
    -- row of a table, so that no row ties another
    starts = Map.keysSet headings <> Map.keysSet codeBlocks <> Set.fromList (outlineItemLines shape <> rowLines)
    rowLines = concat [tableLine table : map rowLine (tableRows table) | table <- outlineTables shape]
    -- a line that ends a paragraph: a blank one, or the first of a block
    ends (n, line) = T.null (T.strip line) || n `Set.member` starts
    go _ _ [] = []
    go heading before numbered@((n, line) : rest)
      | Just title <- Map.lookup n headings = go title "" rest
      | Just to <- Map.lookup n codeBlocks =
          let (block, after) = span ((<= to) . fst) numbered
              code = T.unlines (map snd block)
           in [code | names [heading, before, code]] <> go heading before after
      | T.null (T.strip line) = go heading before rest
      | otherwise =
          let (more, after) = break ends rest
              part = T.unlines (line : map snd more)
              -- a repository named for LocalNet ties nothing
              words' = replaceAll bareUrlPattern " " part
           in [part | names [heading, words']] <> go heading words' after

-- | The words that tie a log or a run to the steps that need a node: the
-- network, a participant or the live suite. "node" is not one of them,
-- as in "the tests that need no node".
nodePlacePattern :: Regex
nodePlacePattern =
  regexI ("\\b(?:" <> nodeWords <> "|live[ -](?:suite|tests?|runs?)|e2e|end[- ]to[- ]end)\\b")

-- | A shared network, where a deployment of the delivery can be checked.
sharedNetworkPattern :: Regex
sharedNetworkPattern = regexI ("\\b" <> sharedNetworks <> "\\b")

-- | An update ID, or the fingerprint of a party ID.
updateIdPattern :: Regex
updateIdPattern = regex "(?<!::)\\b1220[0-9a-f]{64}\\b"

-- | A network the steps can run on.
nodeWordPattern :: Regex
nodeWordPattern = regexI ("\\b(" <> nodeWords <> ")\\b")

-- | The words for a network the steps can run on, or for a node of one.
nodeWords :: Text
nodeWords = "local ?net|cn-quickstart|devnet|testnet|mainnet|sandbox|participants?|validators?"

-- | A run's output, pasted in the report.
runOutputPattern :: Regex
runOutputPattern = regexI "\\btest result: ok\\b|\\b\\d+ (?:passed|passing)\\b"

-- | A public URL of the deployment: a link, or an address in code marks,
-- whose line calls it live, deployed, hosted or a demo, on a host that
-- can serve it. It is missing only where the criteria say the delivery is
-- live, deployed or hosted, and a milestone whose criteria put it on
-- LocalNet, and do not say it is live, needs none, though one it links
-- counts.
deploymentUrl :: Facts -> Answer
deploymentUrl facts
  | ((_, url) : _) <- deploymentLinks (allText facts) = Yes ("the deployment at " <> url)
  | live || (matches deployedPattern criteria && not (matches localNetPattern criteria)) = No "No public URL of the deployment is given."
  | otherwise = CannotTell
  where
    criteria = criteriaText facts
    live = condition CondCriteriaSayLive facts

-- | The criteria name LocalNet.
localNetPattern :: Regex
localNetPattern = regexI "\\blocal ?net\\b"

-- | The criteria say a deployment.
deployedPattern :: Regex
deployedPattern = regexI "\\b(deployed|deployment of|hosted)\\b"

-- | Each link of the text, and each address in code marks, that its line
-- calls live, deployed, hosted or a demo, with that line. The delivery's
-- code, a registry, a local address, a video, docs and the Fund's and the
-- network's own sites deploy nothing of it, and neither does a link whose
-- label calls it docs or a guide.
deploymentLinks :: Text -> [(Text, Text)]
deploymentLinks text =
  [ (line, url)
  | link <- links text <> [coded{linkLine = at} | (at, code) <- codeSpans text, coded <- links code]
  , let url = linkUrl link
        number = linkLine link
  , Just line <- [lineRange number number text]
  , matches deployedWordPattern line
  , isWeb url
  , not (any (`matches` url) [notDeployedPattern, privateAddressPattern, videoPattern, docsHostPattern, docsSitePattern])
  , not (matches guidePattern (linkLabel link))
  ]

-- | The words that call a link the deployment.
deployedWordPattern :: Regex
deployedWordPattern = regexI "\\b(?:live|deployed|hosted|demo)\\b"

-- | An address of the delivery's code, a registry, or the Fund's and the
-- network's own sites, as the Featured App board.
notDeployedPattern :: Regex
notDeployedPattern =
  regexI
    ( "^https?://(?:[\\w-]+\\.)*(?:github\\.com|githubusercontent\\.com|gitlab\\.com|npmjs\\.com|crates\\.io|pypi\\.org"
        <> "|canton\\.foundation|canton\\.network|sync\\.global)\\b"
    )

-- | An address of one machine or a private network, which no reviewer can
-- open.
privateAddressPattern :: Regex
privateAddressPattern =
  regexI
    ( "^https?://(?:(?:[\\w-]+\\.)*local(?:host)?|\\[::1\\]|(?:0|10|127)(?:\\.\\d{1,3}){3}"
        <> "|(?:192\\.168|169\\.254|172\\.(?:1[6-9]|2\\d|3[01])|100\\.(?:6[4-9]|[7-9]\\d|1[01]\\d|12[0-7]))(?:\\.\\d{1,3}){2})(?![\\w.-])"
    )

-- | The words of a link's label that call it docs or a guide.
guidePattern :: Regex
guidePattern =
  regexI
    ( "\\b(?:guides?|docs?|documentation|tutorials?|instructions?|how[- ]to|setup|walkthrough|readme"
        <> "|quick[- ]?start|getting[- ]started)\\b"
    )

-- | One paragraph that says which wallet the flow was tested with, on
-- which network, and shows connect and sign or a recording.
walletShown :: Facts -> Answer
walletShown facts
  | Just one <- firstMaybe good = Yes one
  | matches walletTestedPattern text = No "The report says which wallet the flow was tested with, but the same paragraph does not say on which network or show connect, sign and the result."
  | matches walletWordPattern text = No "A wallet flow is described, but the report does not say which wallet it was tested with."
  | otherwise = No "The report does not say which wallet the flow was tested with, or show it."
  where
    text = allText facts
    good =
      [ paragraph
      | paragraph <- T.splitOn "\n\n" text
      , matches walletTestedPattern paragraph
      , matches networkWordPattern paragraph
      , matches (regexI "\\bconnect\\w*|\\bsign\\w*") paragraph || matches videoPattern paragraph
      ]

-- | The report says a flow was tested with a wallet.
walletTestedPattern :: Regex
walletTestedPattern = regexI "\\b(?:tested|verified|demonstrated|works? with)\\b[^.\\n]{0,80}\\bwallets?\\b"

-- | A word for a wallet.
walletWordPattern :: Regex
walletWordPattern = regexI "\\bwallets?\\b"

-- | A network the flow can run on.
networkWordPattern :: Regex
networkWordPattern = regexI "\\b(?:LocalNet|DevNet|TestNet|MainNet)\\b"

-- | A video or screenshot of the flows, on a line that does not say it is
-- available on request.
recording :: Facts -> Answer
recording facts
  | not (null said) = Yes (sentenceList said)
  | otherwise = No "No video or screenshot of the flows is given."
  where
    text = T.unlines [line | line <- T.lines (allText facts), not (matches onRequestPattern line)]
    said =
      ["a recording" | matches videoPattern text]
        <> ["a screenshot" | matches picturePattern text]

-- | "Available on request" gives nothing to anyone yet.
onRequestPattern :: Regex
onRequestPattern = regexI "\\bon request\\b|\\bupon request\\b"

-- | A docs site, or the docs in the delivered repository.
docsEntry :: Facts -> Answer
docsEntry facts
  | Just url <- firstMatch docsHostPattern text = Yes ("the docs entry point (" <> url <> ")")
  | otherwise = No "No docs URL or index page is given."
  where
    text = allText facts

-- | A host that serves a docs site.
docsHostPattern :: Regex
docsHostPattern =
  regexI "https?://(?:docs\\.[\\w.-]+|[\\w.-]+\\.github\\.io|[\\w.-]+\\.gitbook\\.io|[\\w.-]+\\.readthedocs\\.io|docs\\.rs)\\b"

-- | A pull request, full or short.
upstreamPrs :: Facts -> Answer
upstreamPrs facts
  | matches pullPattern text || matches shortPullPattern text = Yes "the pull requests"
  | otherwise = No "No pull request is linked."
  where
    text = allText facts

shortPullPattern :: Regex
shortPullPattern = regex "(?<![\\w/.@-])[\\w.-]+/[\\w.-]+#\\d+\\b"
