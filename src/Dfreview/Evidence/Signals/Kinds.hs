-- | The signals that apply to particular kinds of milestone: steps that
-- need a node, deployments, wallets, recordings, docs and upstream pull
-- requests.
module Dfreview.Evidence.Signals.Kinds
  ( nodeSteps
  , deploymentUrl
  , deploymentLinks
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
import Dfreview.Checks.Url (bareUrlPattern, isWeb, sameRepo, shortPulls)
import Dfreview.Evidence.Artifacts (showsTestLog, updatePattern)
import Dfreview.Evidence.Checklist.Words (Condition (..))
import Dfreview.Evidence.Kinds (docsWords, publicOnNetwork, sharedNetworks)
import Dfreview.Evidence.Signals.Conditions (condition, toolNames)
import Dfreview.Evidence.Signals.Facts
import Dfreview.Markdown (Heading (..), Link (..), Outline (..), codeSpans, links, outline, ownText, plain, tableRowLines)
import Dfreview.Pdf (isPdfPath)
import Dfreview.Regex (Regex, allMatches, matches, regex, regexI, replaceAll)
import Dfreview.Text (firstWithin, lineRange, plural, sentenceList, upTo, wasWere)
import Dfreview.Types.Check (Check (..), CheckCode (..), Status (..))
import Dfreview.Types.Evidence (itemReason)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))

-- | The steps that need a node: update IDs, a CI run or log tied to the
-- network words, or a deployment on a shared network. Without them, the
-- answer says the report names the network and a command only where a
-- command stands in a part tied to the node, and quotes that command.
-- Where the report names a network and no command at all, it says so.
nodeSteps :: Facts -> Answer
nodeSteps facts
  | matches updatePattern text = Yes "update IDs for the steps that need a node"
  | matches ciRunPattern tied = Yes "a CI run for the steps that need a node"
  | showsTestLog tied = Yes "a log for the steps that need a node"
  | any (matches sharedNetworkPattern . fst) (deploymentLinks text) = Yes "the deployment on the network"
  | namesUnreadReadme facts && not namesBoth =
      Unclear "The review did not read the README that the report names, which may give the steps that need a node."
  | otherwise = No noProof
  where
    text = allText facts
    tied = T.unlines (concatMap (tiedParts . ownText . reportBody) (allComments facts))
    namesNetwork = matches nodeWordPattern text
    -- the report names the network and a command itself, so a README adds neither
    namesBoth = namesNetwork && isJust (stepsIn text)
    noProof
      | not namesNetwork =
          "No network, steps, log or update IDs are given for the steps that need a node."
      | Just command <- stepsIn tied =
          "The report names the network and a command (" <> command <> "), but no log, CI run or update IDs show that steps that need a node ran."
      | not namesBoth =
          "The report gives no build or test command, log, CI run or update IDs for the steps that need a node."
      | otherwise =
          "No log, CI run or update IDs show that steps that need a node ran."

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
    rowLines = concatMap tableRowLines (outlineTables shape)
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
              -- read alone with its indent, a nested item would be code
              part = T.stripStart (T.unlines (line : map snd more))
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

-- | A network the steps can run on.
nodeWordPattern :: Regex
nodeWordPattern = regexI ("\\b(" <> nodeWords <> ")\\b")

-- | The words for a network the steps can run on, or for a node of one.
nodeWords :: Text
nodeWords = "local ?net|cn-quickstart|devnet|testnet|mainnet|sandbox|participants?|validators?"

-- | A public URL of the deployment: a link, or an address in code marks,
-- whose line calls it the deployment ('deployedWordPattern'), on a host that
-- can serve it. It is missing only where the criteria say the delivery is
-- live, deployed or hosted, and a milestone whose criteria put it on
-- LocalNet, and do not say it is live, needs none, though one it links
-- counts.
deploymentUrl :: Facts -> Answer
deploymentUrl facts
  | ((_, url) : _) <- deploymentLinks (allText facts) = Yes ("the deployment at " <> url)
  | live || (matches deployedPattern criteria && not (matches localNetPattern criteria)) =
      No "No public URL of the deployment is given."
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
-- calls the deployment ('deployedWordPattern'), with that line. The
-- delivery's code, a registry, a local address, a video, docs, a PDF and the
-- Fund's and the network's own sites deploy nothing of it, and neither does
-- a link whose label calls it docs or a guide.
deploymentLinks :: Text -> [(Text, Text)]
deploymentLinks text =
  [ (line, url)
  | link <- links text <> [coded{linkLine = at} | (at, code) <- codeSpans text, coded <- links code]
  , let url = linkUrl link
        number = linkLine link
  , Just line <- [lineRange number number text]
  , any (matches deployedWordPattern) [line, shownLine line]
  , isWeb url
  , not (any (`matches` url) [notDeployedPattern, privateAddressPattern, videoPattern, docsSitePattern, docsPathPattern])
  , not (matches guidePattern (linkLabel link))
  , not (isPdfPath url)
  ]

-- | The words that call a link the deployment: live, deployed, hosted, a demo
-- or a public deployment, or that it is up, running, available or online on a
-- shared network or at an address. What is available on npm or runs on Node
-- is a tool or a library, and no deployment.
deployedWordPattern :: Regex
deployedWordPattern =
  regexI ("\\b(?:live|deployed|hosted|demo|public deployment|" <> publicOnNetwork <> "|" <> isUp <> ")\\b")
  where
    isUp = "(?:is|are) (?:now )?(?:up(?: and running)?|running|available|online) (?:at" <> address <> "|on (?:https?|" <> network <> "))"
    -- an address soon after it, also behind its link's label, and no speed or version
    address = "(?:[^\\d.;,]{1,40}| \\[[^\\]]*\\]\\()https?"
    network = "(?:[\\w-]+ ){0,2}" <> sharedNetworks

-- | An address of the delivery's code, a registry, a Google document, or the
-- Fund's and the network's own sites, as the Featured App board.
notDeployedPattern :: Regex
notDeployedPattern = addressOn (codeHosts <> "|" <> registryHosts <> "|docs\\.google\\.com|" <> networkSiteHosts)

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
    ( "\\b(?:"
        <> docsWords
        <> "|doc|instructions?|how[- ]to|setup|walkthrough|quick[- ]?start|getting[- ]started)\\b"
    )

-- | Which wallet the flow was tested with, on which network, and connect or
-- sign, all from the paragraphs that say the first. A recording shows the
-- flow wherever the report links it, a picture only in these paragraphs. The
-- answer names only what is missing.
walletShown :: Facts -> Answer
walletShown facts
  | null missing = Yes "the wallet, the network and the flow"
  | not (null naming) =
      No ("The report says which wallet the flow was tested with, but the same paragraph does not " <> T.intercalate " or " missing <> ".")
  | matches walletWordPattern text =
      No "The report speaks of a wallet, but does not say which one the flow was tested with."
  | otherwise =
      No "The report does not say which wallet the flow was tested with, or show it."
  where
    text = allText facts
    naming = filter namesWallet (T.splitOn "\n\n" text)
    missing =
      ["say on which network" | not (any (matches networkWordPattern) naming)]
        <> ["show connect, sign and the result" | not (any showsFlow naming || any (matches videoPattern . linkUrl) (links text))]
    showsFlow paragraph = matches flowStepPattern paragraph || matches videoPattern paragraph

-- | Whether a paragraph says which wallet the flow was tested with. A name
-- after the word for a wallet may be in bold, in code marks or linked, so
-- each line is read as a reader sees it, and alone, since one item of a
-- list says nothing of the next.
namesWallet :: Text -> Bool
namesWallet paragraph =
  matches walletTestedPattern paragraph || any (matches walletNamePattern . shownLine) (T.lines paragraph)

-- | A line as a reader sees it, so that a name is found in bold and in the
-- label of a link too. With its indent, a nested item would be code.
shownLine :: Text -> Text
shownLine = plain . T.stripStart

-- | The report says a flow was tested with a wallet, or works with one.
-- A flow that was tested or works with any, every, each or all wallets
-- names none.
walletTestedPattern :: Regex
walletTestedPattern =
  regexI ("\\b(?:" <> testedWords <> "|works? with)\\b(?!(?: with)?" <> anyWallet <> ")[^.\\n]{0,80}\\bwallets?\\b")
  where
    anyWallet = "[\\s*_]+(?:any|every|each|all)[\\s*_]+(?:[\\w-]+[\\s*_]+){0,2}wallets?\\b"

-- | The words that say a flow was tested.
testedWords :: Text
testedWords = "tested|verified|demonstrated"

-- | The name of a wallet after the word for one: in a list of two or more,
-- as in "a CIP-0103 wallet (Acme, Beta)", or as what the wallet was tested
-- with, as in "the wallet flow was tested with Acme". A name starts with a
-- capital, though others in the list may not. A network, a tool, a CIP, a
-- step of the flow and a word before examples are none.
walletNamePattern :: Regex
walletNamePattern =
  regex ("(?i:\\bwallets?)(?:" <> listed <> "|" <> testedWith <> ")\\s+" <> name)
  where
    -- also after a label such as "Wallets tested:"
    listed = "(?i:\\s+(?:" <> testedWords <> "))?\\s*[:(]\\s*(?:" <> small <> ",\\s+)*" <> name <> "(?:,\\s+" <> small <> ")*(?:,|\\s+(?:and|&))"
    testedWith = "(?i:(?:[^\\w.]+(?:" <> flowWords <> "))*[^\\w.]+(?:" <> testedWords <> ")\\s+with:?)"
    flowWords = flowSteps <> "|flows?|integrations?|support|is|are|was|were|has|have|been"
    name = "(?!(?i:" <> nodeWords <> "|" <> toolNames <> "|CIP\\d*|" <> flowSteps <> "|like|including)\\b)\\p{Lu}[\\w-]*(?: \\p{Lu}[\\w-]*)*"
    small = "\\p{Ll}[\\w-]*"

-- | The steps of a wallet flow: connect and sign.
flowStepPattern :: Regex
flowStepPattern = regexI ("\\b(?:" <> flowSteps <> ")")

-- | The words for the steps of a wallet flow.
flowSteps :: Text
flowSteps = "connect\\w*|sign\\w*"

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

-- | The delivery's docs: a docs site or a docs page of a site that is not
-- the network's own, or the docs folder or index page of a delivered
-- repository. Code cannot tell another project's docs site from the
-- delivery's, so a library's docs page counts too. The item asks for
-- hosted docs: the folder is Markdown in the repository, which counts only
-- where the criteria ask for docs there alone ('docsInRepository').
docsEntry :: Facts -> Answer
docsEntry facts
  | (url : _) <- hosted = entry url
  | docsInRepository facts, (url : _) <- inRepository = entry url
  | (url : _) <- inRepository = No ("The report links docs only in the repository (" <> url <> "), not hosted docs.")
  | otherwise = No "No docs URL or index page is given."
  where
    text = allText facts
    hosted = filter ownDocs (allMatches docsSitePattern text <> allMatches docsPathPattern text)
    inRepository = [url | [url, repo] <- hits repositoryDocsPattern text, delivered repo] <> allMatches indexPagePattern text
    delivered repo = any (sameRepo repo . targetRepo) (contextTargets (factsContext facts))
    entry url = Yes ("the docs entry point (" <> url <> ")")

-- | Whether the criteria ask for docs only in the repository: each one
-- that names docs names the repository or a README too.
docsInRepository :: Facts -> Bool
docsInRepository facts = all (matches repositoryWordPattern) (filter (matches docsWordPattern) (criteriaTexts facts))

-- | A word of a criterion for docs.
docsWordPattern :: Regex
docsWordPattern = regexI ("\\b(?:" <> docsWords <> ")\\b")

-- | A word of a criterion that places the docs in the repository.
repositoryWordPattern :: Regex
repositoryWordPattern = regexI "\\b(?:readmes?|repos?|repositor(?:y|ies))\\b"

-- | A repository's docs folder, a folder in it, or the index page in it,
-- with the repository's name. One page of the folder is no entry point,
-- and a full stop, a comma or a bracket may end the folder's address.
repositoryDocsPattern :: Regex
repositoryDocsPattern = regexI ("(" <> repository <> "(?:" <> T.intercalate "|" [folder, folderInIt, indexPage] <> "))")
  where
    repository = "(?:https?://)?(?:www\\.)?github\\.com/([\\w.-]+/[\\w.-]+)/"
    folder = "(?:tree|blob)/[^/\\s]+/docs" <> end
    folderInIt = "tree/[^/\\s]+/docs(?:/[\\w-]+)+" <> end
    indexPage = "blob/[^/\\s]+/" <> docsIndexPage
    -- the address ends here, with no more of a name after it
    end = "/?(?![\\w/-]|\\.\\w)"

-- | The index page of the docs folder by its path in the delivered
-- repository, also from @./@ or @/@, not as a part of another address.
indexPagePattern :: Regex
indexPagePattern = regexI ("(?<![\\w/.-])(?:\\.?/)?" <> docsIndexPage)

-- | The index page of a docs folder, by its path in the repository.
docsIndexPage :: Text
docsIndexPage = "docs/(?:README|index|SUMMARY)\\.md\\b"

-- | A pull request, full or short. Code cannot tell what replaced one that
-- was closed without being merged, so the answer names those that the report
-- does not itself call closed, as many as the item's line has room for, with
-- the others counted.
upstreamPrs :: Facts -> Answer
upstreamPrs facts
  | not (null unmerged) = Unclear (firstWithin itemReason (map naming [8, 7 .. 2]) (naming 1))
  | matches pullPattern text || not (null (shortPulls text)) = Yes "the pull requests"
  | otherwise = No "No pull request is linked."
  where
    text = allText facts
    naming n =
      "The report cites "
        <> plural (length unmerged) "pull request"
        <> " that "
        <> wasWere (length unmerged)
        <> " closed without being merged: "
        <> upTo n (`plural` "more pull request") unmerged
        <> "."
    -- the check of one that the report calls closed passes
    unmerged =
      [ checkSubject check
      | check <- checksOf facts "MS-EVIDENCE"
      , checkCode check == Just ClosedUnmerged
      , checkStatus check /= Pass
      ]
