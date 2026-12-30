-- | What a failed run needed that the test environment does not give, and
-- the line of its log that shows it: a running Canton node, a fresh ledger,
-- Docker, a browser, credentials, a Python module, the network or any other
-- service. Also the first failed test that needed none of these, and its error.
--
-- Once tests are counted as failed, a need is read in each failed test's
-- own report ("Dfreview.Sandbox.Output.Reports"), and it stands only when
-- every report shows one: a need that a passing test printed, or one beside
-- a test that failed for a reason of its own, excuses nothing. A log that
-- reports on fewer tests than failed, as one of a runner whose reports are
-- not read, shows no need, and its failed tests stand.
module Dfreview.Sandbox.Output.Needs
  ( Need (..)
  , withNeeds
  , testsNeed
  , ownFailure
  , logNeed
  , noLogin
  , noNetwork
  , localnetNeeds
  ) where

import Control.Monad (guard)
import Data.List (find, tails)
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, matches, regex, regexI)
import Dfreview.Sandbox.Localnet.Attach (loopbackNames)
import Dfreview.Sandbox.Output.Reports (Report (..))
import Dfreview.Sandbox.Output.Reports.Error (reportError, whereItFailed)
import Dfreview.Text (cut, linesOf)
import Dfreview.Types.Sandbox (Network (..))

-- | What a failed run needed that the test environment does not give.
data Need = Need
  { needWhat :: Text
  -- ^ What it needed, as 'needs' names it, such as @a running Canton node@.
  , needLine :: Text
  -- ^ The line of the log that shows it.
  }
  deriving stock (Eq, Show)

-- | The reports in a log, each with the need that it shows on this network,
-- which 'testsNeed' and 'ownFailure' both go by. A report that several failed
-- tests share is read once, so that a log takes a time that grows with its
-- length.
withNeeds :: Network -> [Report] -> [(Report, Maybe Need)]
withNeeds network reports = [(report, reportNeed network report) | report <- reports]

-- | The need that the first failed test's report shows, when the report of
-- every failed test shows one, given how many tests failed and the reports in
-- the log with their needs.
testsNeed :: Int -> [(Report, Maybe Need)] -> Maybe Need
testsNeed failed reports = do
  guard (sum (map (reportTests . fst) reports) >= failed)
  listToMaybe =<< traverse snd reports

-- | The name and the error of the first failed test whose report gives both
-- and shows no need, given the reports in the log with their needs. A go test
-- that panicked, for one, has no error in its report. A long name is cut, so
-- that the error stays in sight.
ownFailure :: [(Report, Maybe Need)] -> Maybe Text
ownFailure reports =
  listToMaybe
    [ cut 120 name <> ": " <> line
    | (report, Nothing) <- reports
    , Just name <- [reportName report]
    , Just line <- [reportError (reportLines report)]
    ]

-- | The need that a failed test's report shows. The name of the test is not
-- in its report, and the lines of 'whereItFailed' are not read: a test of
-- what a client does when no node answers can have the words of a need
-- there, whatever made it fail.
reportNeed :: Network -> Report -> Maybe Need
reportNeed network = needIn network . filter (not . matches whereItFailed) . reportLines

-- | The need that a whole log shows, given the network and the log without
-- its colour codes. Of several, 'needIn' says which. A line with Rust's
-- @Err(NotPresent)@ is passed over, since a build script prints that value of a
-- variable that it can do without.
logNeed :: Network -> Text -> Maybe Need
logNeed network = needIn network . filter (not . T.isInfixOf "Err(NotPresent)") . linesOf

-- | The need that some lines show, in the order of 'needs'. A port or a
-- name of LocalNet that did not answer comes first, whatever words the
-- client had for it. On the review's LocalNet, which serves them all, a
-- line that names one shows none of 'localnetNeeds'. Beside one that did
-- not answer, a line with no port shows none of them either, since Java,
-- Node and a project's own exception say the same refusal once more without
-- the address.
needIn :: Network -> [Text] -> Maybe Need
needIn network ls
  | network == Offline, Just line <- missed = Just (Need cantonNode line)
  | otherwise = listToMaybe (mapMaybe shown needs)
  where
    missed = unanswered ls
    shown (need, patterns) =
      Need need <$> find (\l -> any (`matches` l) patterns && not (served need l || ownBuilds l)) ls
    served need l =
      network == Localnet
        && need `elem` localnetNeeds
        && (matches localnetEndpoint l || saidAgain l)
    saidAgain l = isJust missed && not (matches anyPort l)
    -- the ledger of a run without LocalNet is its own and starts empty, so
    -- the delivery put both builds there
    ownBuilds l = network /= Localnet && matches twoBuilds l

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
  , ("a fresh ledger", usedLedger)
  , ("Docker", noDocker)
  , ("a browser", noBrowser)
  , ("credentials", noCredentials)
  , ("a Python module", noModule)
  , ("the network", noNetwork)
  , (runningService, [regexI (connectionRefused <> "|" <> notConnected)])
  ]

-- | The words of a line that shows that a Canton node did not answer. After
-- the words a client has for any address, as @cannot connect to host@, a
-- node's port counts and its name does not, since @docs.canton.network@
-- has that name too. Daml Script gives no address, only its own command.
noNode :: [Regex]
noNode =
  [ regexI ("(?:\\b(?:" <> names <> ")\\b|" <> nodePort <> ")" <> near <> "(?:" <> silent <> ")")
  , regexI ("(?:" <> refused <> ")" <> near <> "(?:\\b(?:" <> names <> "|ledger)\\b|" <> nodePort <> ")")
  , regexI ("(?:" <> notConnected <> ")" <> near <> nodePort)
  , regexI (nodePort <> near <> "max retries exceeded")
  , regex "\\bCommand \\w+ failed: UNAVAILABLE\\b"
  ]
  where
    -- a bare ledger counts only after the words, since before them it can
    -- be the name of a test's file
    names = "canton|localnet|participant|ledger api|json api|splice"
    silent = refused <> "|" <> notConnected <> "|not running|(?<!network is )unreachable"
    -- a client can print an address or a cause between the two
    near = ".{0,160}?"

-- | The words of a line that shows that a party, a user or another build of a
-- package was on the ledger already, or that the ledger's time was past the
-- one that a script set, as a Canton node and Daml Script say it. The scripts
-- of a package share the ledger of their sandbox, and the runs of a review
-- that of its LocalNet, so another of them can be the cause, or the package
-- that provisioning uploads. A node's error code alone does not count, since
-- a project's own test can name it.
usedLedger :: [Regex]
usedLedger =
  [ regex "\\bParty already exists: party |\\bcreating user failed, as user \\S+ already exists\\b"
  , regex "\\bDaml\\.Script\\.Internal\\.\\S*:UserAlreadyExists\\b"
  , twoBuilds
  , regex "\\bSetting time backwards is not allowed\\b"
  ]

-- | A participant's refusal of a second build of a package at one version.
twoBuilds :: Regex
twoBuilds = regex "\\bTried to vet two packages with the same name and version\\b"

-- | The words of a line that shows that no Docker daemon answered, as
-- Docker's own client, Go programs, Testcontainers and scripts print it, or
-- that there is no @docker@ program, as Go, a shell, Node and Python say it.
noDocker :: [Regex]
noDocker =
  [ regexI "Cannot connect to the Docker daemon"
  , regexI "/var/run/docker\\.sock"
  , regexI "Could not find a valid Docker environment"
  , regexI "Docker daemon (?:is )?not (?:reachable|running)"
  , regexI "\\bdocker\"?: (?:executable file |command )?not found|spawn docker ENOENT|No such file or directory: 'docker'"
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
-- @ReferenceError: SIGNING_KEY is not defined@. Rust ends an error in
-- @NotPresent@ for a variable that is not set, also inside an error of the
-- project's own, as in @Env(NotPresent)@.
noCredentials :: [Regex]
noCredentials =
  [ regexI (variable <> ".{0,80}?\\b(?:not found|" <> unset <> ")|\\bmissing\\s+(?:required\\s+)?" <> variable)
  , regex (secret <> ".{0,60}?\\b(?:" <> unset <> ")")
  , regexI "\\b(?:missing|no)\\s+(?:api[ _-]?key|credentials?|access token|auth(?:entication)? token)\\b"
  , regex "\\bNotPresent\\b|KeyError: '[A-Z][A-Z0-9]*_[A-Z0-9_]+'"
  , noLogin
  ]
  where
    variable = "\\b(?:environment variable|env var)s?\\b"
    secret = "(?<!ReferenceError: )(?<!NameError: name ')\\b[A-Z][A-Z0-9_]*_(?:KEY|TOKEN|SECRET|PASSWORD|MNEMONIC|CREDENTIALS?)\\b"
    unset = "not set|not defined|undefined|missing|required|must be set|is empty"

-- | The words of a line that shows that a server wanted a login which the
-- client did not have, as git, ssh, npm and Docker print them.
noLogin :: Regex
noLogin = regexI "could not read Username for|Permission denied \\(publickey\\)|\\bE401\\b|401 Unauthorized|authentication required"

-- | The words of a line that shows that a Python module is not installed. The
-- project can declare it in a place that "Dfreview.Sandbox.Plan.Python" does
-- not read.
noModule :: [Regex]
noModule = [regex "\\bModuleNotFoundError: No module named "]

-- | The words of a line that shows that a host was not found or not
-- reached, and what npm, Go and cargo, or Maven and Gradle, print offline
-- for what the fetch did not download, or Next.js for a font that its build
-- downloads.
noNetwork :: [Regex]
noNetwork =
  [ regexI notResolved
  , regexI "ENETUNREACH|Network is unreachable"
  , regexI "ENOTCACHED|module lookup disabled by GOPROXY=off|--offline was specified"
  , regexI "has not been downloaded from it before|available for offline mode"
  , regexI "Failed to fetch .+ from Google Fonts"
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

-- | The port of any address, as a client names it. A number of fewer than
-- four digits is none, since it can be the line of a source file, as in
-- ScalaTest's @(LedgerSpec.scala:22)@, or the end of Node's address @::1@.
anyPort :: Regex
anyPort = regexI (beforePort <> "\\d{4,}")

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
-- there. Go prints the IPv6 loopback address in brackets, gRPC for Python
-- with the brackets escaped, Node without. Java prints it in full and puts
-- a slash after a host's name, then its address or @<unresolved>@, as in
-- @localhost/[0:0:0:0:0:0:0:1]:3975@.
localnetEndpoint :: Regex
localnetEndpoint = regexI (service <> "|\\bnginx:(?:2000|3000|4000)\\b|\\b(?:" <> T.intercalate "|" loopbackNames <> ")\\.localhost\\b")
  where
    service = host <> "(?:/[\\w.:<>\\[\\]]+)?" <> beforePort <> "(?:[234](?:901|902|903|961|975)|5012|5014)\\b"
    host = "(?:\\b(?:localhost|canton|splice)|127\\.0\\.0\\.1|\\[(?:::1|(?:0:){7}1)\\]|%5B::1%5D|(?<![\\w:])::1)"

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

-- | What a client says when it finds no address for a host's name. Node's word
-- is taken whole, since the letters stand in @FileNotFoundError@ too.
notResolved :: Text
notResolved =
  "\\bENOTFOUND\\b|EAI_AGAIN|Could not resolve host|Temporary failure in name resolution"
    <> "|Name or service not known|failed to lookup address|no such host|server misbehaving"
