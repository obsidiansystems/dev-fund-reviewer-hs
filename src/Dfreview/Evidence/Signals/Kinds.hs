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
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Evidence.Checklist.Words (Condition (..))
import Dfreview.Evidence.Signals.Conditions (condition)
import Dfreview.Evidence.Signals.Facts
import Dfreview.Markdown (Link (..), links)
import Dfreview.Regex (Regex, firstMatch, matches, regex, regexI)
import Dfreview.Text (lineRange, sentenceList)

-- | The steps that need a node: update IDs, a CI run or log tied to the
-- network words, or a deployment on a shared network.
nodeSteps :: Facts -> Answer
nodeSteps facts
  | matches updateIdPattern text = Yes "update IDs for the steps that need a node"
  | matches ciRunPattern text && matches nodeWordPattern text = Yes "a CI run for the steps that need a node"
  | matches runOutputPattern text && matches nodeWordPattern text = Yes "a log for the steps that need a node"
  | matches nodeWordPattern text, Just _ <- commandOf text = No "The report names the network and a command, but no log, CI run or update IDs show that steps that need a node ran."
  | Map.null (factsReadmes facts) && matches readmeWordPattern text = CannotTell
  | otherwise = No "No network, steps, log or update IDs are given for the steps that need a node."
  where
    text = allText facts

-- | An update ID, or the fingerprint of a party ID.
updateIdPattern :: Regex
updateIdPattern = regex "(?<!::)\\b1220[0-9a-f]{64}\\b"

-- | A network the steps can run on.
nodeWordPattern :: Regex
nodeWordPattern = regexI "\\b(localnet|cn-quickstart|devnet|testnet|mainnet|sandbox|participants?|validators?)\\b"

-- | A run's output, pasted in the report.
runOutputPattern :: Regex
runOutputPattern = regexI "\\btest result: ok\\b|\\b\\d+ (?:passed|passing)\\b"

-- | A public URL of the deployment: a link whose label or line calls it
-- live, deployed, hosted or a demo, on a host that can serve it. It is
-- missing only where the criteria say the delivery is live, deployed or
-- hosted, and a milestone whose criteria put it on LocalNet, and do not
-- say it is live, needs none, though one it links counts.
deploymentUrl :: Facts -> Answer
deploymentUrl facts
  | ((_, url) : _) <- deploymentLinks (allText facts) = Yes ("the deployment at " <> url)
  | matches (regexI "\\blocalnet\\b") criteria && not live = CannotTell
  | live || matches deployedPattern criteria = No "No public URL of the deployment is given."
  | otherwise = CannotTell
  where
    criteria = criteriaText facts
    live = condition CondCriteriaSayLive facts

-- | The criteria say a deployment.
deployedPattern :: Regex
deployedPattern = regexI "\\b(deployed|deployment of|hosted)\\b"

-- | Each link of the text that its line calls live, deployed, hosted or a
-- demo, with that line. The delivery's code, a registry, a local address,
-- a video, docs and the Fund's and the network's own sites deploy
-- nothing of it, and neither does a link whose label calls it docs or a
-- guide.
deploymentLinks :: Text -> [(Text, Text)]
deploymentLinks text =
  [ (line, url)
  | link <- links text
  , let url = linkUrl link
  , Just line <- [lineRange (linkLine link) (linkLine link) text]
  , matches deployedWordPattern line
  , "https://" `T.isPrefixOf` url || "http://" `T.isPrefixOf` url
  , not (any (`matches` url) [notDeployedPattern, videoPattern, docsHostPattern])
  , not (matches guidePattern (linkLabel link))
  ]

-- | The words that call a link the deployment.
deployedWordPattern :: Regex
deployedWordPattern = regexI "\\b(?:live|deployed|hosted|demo)\\b"

-- | An address of the delivery's code, a registry, the Fund's and the
-- network's own sites, as the Featured App board, or a local address,
-- which no reviewer can open.
notDeployedPattern :: Regex
notDeployedPattern =
  regexI
    ( "^https?://(?:[\\w-]+\\.)*(?:github\\.com|githubusercontent\\.com|npmjs\\.com|crates\\.io|pypi\\.org"
        <> "|canton\\.foundation|canton\\.network|sync\\.global)\\b"
        <> "|^https?://(?:(?:[\\w-]+\\.)*localhost|127\\.0\\.0\\.1|0\\.0\\.0\\.0|\\[::1\\])(?![\\w.-])"
    )

-- | The words of a link's label that call it docs or a guide.
guidePattern :: Regex
guidePattern =
  regexI
    ( "\\b(?:guides?|docs?|documentation|tutorials?|instructions?|how[- ]to|setup|walkthrough|readme"
        <> "|quick-?start|getting[- ]started)\\b"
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
