-- | What a failed run needed that the test environment does not give, and
-- the line of its log that shows it: a running Canton node, Docker, a
-- browser, credentials, the network or any other service.
module Dfreview.Sandbox.Output.Needs
  ( Need (..)
  , logNeed
  ) where

import Data.List (find, tails)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, matches, regex, regexI)
import Dfreview.Sandbox.Localnet.Attach (loopbackNames)
import Dfreview.Text (linesOf)
import Dfreview.Types.Sandbox (Network (..))

-- | What a failed run needed that the test environment does not give.
data Need = Need
  { needWhat :: Text
  -- ^ What it needed, as 'needs' names it, such as @a running Canton node@.
  , needLine :: Text
  -- ^ The line of the log that shows it.
  }
  deriving stock (Eq, Show)

-- | The need that a whole log shows, given the network and the log without
-- its colour codes. Of several, 'needIn' says which.
logNeed :: Network -> Text -> Maybe Need
logNeed network = needIn network . linesOf

-- | The need that some lines show, in the order of 'needs'. A port or a
-- name of LocalNet that did not answer comes first, whatever words the
-- client had for it. On the review's LocalNet, which serves them all, a
-- line that names one shows none of 'localnetNeeds'.
needIn :: Network -> [Text] -> Maybe Need
needIn network ls
  | network == Offline, Just line <- unanswered ls = Just (Need cantonNode line)
  | otherwise = listToMaybe (mapMaybe shown needs)
  where
    shown (need, patterns) =
      Need need <$> find (\l -> any (`matches` l) patterns && not (served need l)) ls
    served need l =
      network == Localnet && need `elem` localnetNeeds && matches localnetEndpoint l

-- | The need that the review's LocalNet meets at its own ports and names.
cantonNode :: Text
cantonNode = "a running Canton node"

-- | The need of any other service, such as a project's own database.
runningService :: Text
runningService = "a running service"

-- | The needs that a LocalNet can meet. The line of a client that did not
-- reach one of its ports can have the words of either.
localnetNeeds :: [Text]
localnetNeeds = [cantonNode, runningService]

-- | What a failed run can need that the test environment does not give, in
-- the order in which it is named, each with the words of a line that shows
-- it. Any other service, such as a database, comes last: a client that
-- found no address for a host's name can say that it did not connect too.
needs :: [(Text, [Regex])]
needs =
  [ (cantonNode, noNode)
  , ("Docker", noDocker)
  , ("a browser", noBrowser)
  , ("credentials", noCredentials)
  , ("the network", noNetwork)
  , (runningService, [regexI (connectionRefused <> "|" <> notConnected)])
  ]

-- | The words of a line that shows that a Canton node did not answer. After
-- the words a client has for any address, as @cannot connect to host@, a
-- node's port counts and its name does not, since @docs.canton.network@
-- has that name too.
noNode :: [Regex]
noNode =
  [ regexI ("(?:\\b(?:" <> names <> ")\\b|" <> nodePort <> ")" <> near <> "(?:" <> silent <> ")")
  , regexI ("(?:" <> refused <> ")" <> near <> "(?:\\b(?:" <> names <> "|ledger)\\b|" <> nodePort <> ")")
  , regexI ("(?:" <> notConnected <> ")" <> near <> nodePort)
  , regexI (nodePort <> near <> "max retries exceeded")
  ]
  where
    -- a bare ledger counts only after the words, since before them it can
    -- be the name of a test's file
    names = "canton|localnet|participant|ledger api|json api|splice"
    silent = refused <> "|" <> notConnected <> "|not running|(?<!network is )unreachable"
    -- a client can print an address or a cause between the two
    near = ".{0,160}?"

-- | The words of a line that shows that no Docker daemon answered, as
-- Docker's own client, Go programs and Testcontainers print it.
noDocker :: [Regex]
noDocker =
  [ regexI "Cannot connect to the Docker daemon"
  , regexI "/var/run/docker\\.sock"
  , regexI "Could not find a valid Docker environment"
  ]

-- | The words of a line that shows that a browser is not installed, as
-- Playwright, Puppeteer, Cypress and Selenium print it.
noBrowser :: [Regex]
noBrowser =
  [ regexI "Executable doesn't exist at \\S*ms-playwright|\\bplaywright install\\b"
  , regexI "Could not find \\S+ \\((?:ver|rev)\\."
  , regexI "Cypress binary is missing"
  , regexI "Unable to obtain driver for\\b"
  ]

-- | The words of a line that shows that a credential is not set or was
-- refused. A variable's own name with @not found@ after it is not one,
-- since @UNKNOWN_TOKEN: instrument not found@ is a project's own error,
-- and neither is a name that the code never defined, as in
-- @ReferenceError: SIGNING_KEY is not defined@.
noCredentials :: [Regex]
noCredentials =
  [ regexI (variable <> ".{0,80}?\\b(?:not found|" <> unset <> ")|\\bmissing\\s+(?:required\\s+)?" <> variable)
  , regex (secret <> ".{0,60}?\\b(?:" <> unset <> ")")
  , regexI "\\b(?:missing|no)\\s+(?:api[ _-]?key|credentials?|access token|auth(?:entication)? token)\\b"
  , regex "\\bNotPresent\\b|KeyError: '[A-Z][A-Z0-9]*_[A-Z0-9_]+'"
  , regexI "could not read Username for|Permission denied \\(publickey\\)|\\bE401\\b|401 Unauthorized|authentication required"
  ]
  where
    variable = "\\b(?:environment variable|env var)s?\\b"
    secret = "(?<!ReferenceError: )(?<!NameError: name ')\\b[A-Z][A-Z0-9_]*_(?:KEY|TOKEN|SECRET|PASSWORD|MNEMONIC|CREDENTIALS?)\\b"
    unset = "not set|not defined|undefined|missing|required|must be set|is empty"

-- | The words of a line that shows that a host was not found or not
-- reached, and what npm, Go and cargo, or Maven and Gradle, print offline
-- for what the fetch did not download.
noNetwork :: [Regex]
noNetwork =
  [ regexI notResolved
  , regexI "ENETUNREACH|Network is unreachable"
  , regexI "ENOTCACHED|module lookup disabled by GOPROXY=off|--offline was specified"
  , regexI "has not been downloaded from it before|available for offline mode"
  ]

-- | A port where a Canton node answers by default, alone as with
-- @dpm sandbox@ or on LocalNet. Go and Python's requests name it before
-- they say that nothing answered there, and Node, Java, curl, Python's
-- aiohttp and Rust's reqwest after.
nodePort :: Text
nodePort = beforePort <> "(?:6865|7575|5001|5011|5003|2901|2975|3901|3975|4901|4975)\\b"

-- | What stands between a host and its port: a colon, or a client's own
-- words, as in curl's @localhost port 3975@. Python's requests puts the
-- host in quotes and @port=3975@ after it.
beforePort :: Text
beforePort = "(?::| port |', port=)"

-- | The first line that names one of LocalNet's ports or names, where it
-- or a line beside it says that nothing answered there.
unanswered :: [Text] -> Maybe Text
unanswered ls =
  listToMaybe
    [ line
    | before : line : after : _ <- tails ("" : ls <> [""])
    , matches localnetEndpoint line
    , any (matches noAnswer) [before, line, after]
    ]

-- | One of LocalNet's ports or names, as the forwarders and the run
-- network serve them: its nodes' ports on the loopback address or a
-- service's name, nginx's ports, and the @*.localhost@ names of its apps.
-- Plain @localhost:4000@ is any web server's, so only the names count
-- there. Go prints the IPv6 loopback address in brackets, Node without.
-- Java puts a slash and the address after a host's name.
localnetEndpoint :: Regex
localnetEndpoint = regexI (service <> "|\\bnginx:(?:2000|3000|4000)\\b|\\b(?:" <> T.intercalate "|" loopbackNames <> ")\\.localhost\\b")
  where
    service = host <> "(?:/\\d+\\.\\d+\\.\\d+\\.\\d+)?" <> beforePort <> "(?:[234](?:901|902|903|961|975)|5012|5014)\\b"
    host = "(?:\\b(?:localhost|canton|splice)|127\\.0\\.0\\.1|\\[::1\\]|(?<![\\w:])::1)"

-- | What a client says when nothing answers at an address.
noAnswer :: Regex
noAnswer = regexI (refused <> "|" <> notConnected <> "|" <> notResolved <> "|unreachable")

-- | What a client says when an address refused its connection.
connectionRefused :: Text
connectionRefused = "ECONNREFUSED|connection refused"

-- | The same, and gRPC's word for a server it did not reach for any cause.
refused :: Text
refused = connectionRefused <> "|UNAVAILABLE"

-- | What a client says when it did not reach an address, for any cause.
notConnected :: Text
notConnected = "could(?: not|n't) connect|cannot connect|failed to connect|error sending request"

-- | What a client says when it finds no address for a host's name.
notResolved :: Text
notResolved =
  "ENOTFOUND|EAI_AGAIN|Could not resolve host|Temporary failure in name resolution"
    <> "|Name or service not known|failed to lookup address|no such host|server misbehaving"
