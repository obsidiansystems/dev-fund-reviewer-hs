-- | Which need a log shows, by the words of what lacked it on each network
-- and by the reports of its failed tests, and which of those tests failed
-- for a reason of its own.
module Dfreview.Sandbox.Output.NeedsSpec (spec) where

import Data.Foldable (forM_)
import Data.Text qualified as T
import Dfreview.Regex (matches)
import Dfreview.Sandbox.Output.Needs (Need (..), logNeed, noLogin, noNetwork, ownFailures, testsNeed, withNeeds)
import Dfreview.Sandbox.Output.Reports (Report (..), failedReports)
import Dfreview.Sandbox.Output.Reports.Common (ofOne)
import Dfreview.Types.Sandbox (Network (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "logNeed" $ do
    let needed need line = logNeed Offline line `shouldBe` Just Need{needWhat = need, needLine = line}

    it "names each need from the words of what lacked it, the network after those that name what they lack, and any other service last" $ do
      let noDocker = "Cannot connect to the Docker daemon at unix:///run/user/1000/docker.sock. Is the docker daemon running?"
          noHost = "Error: getaddrinfo ENOTFOUND api.example.org"
          takenParty = "Command AllocateParty failed: INVALID_ARGUMENT: Party already exists: party Alice::1220d42e4dc9... is already allocated on this node"
          noModule = "ModuleNotFoundError: No module named 'hypothesis'"
          inOrder = ["Error: the participant at ledger.example.com is unreachable", takenParty, noDocker, "Run \"playwright install chrome\"", "npm error code E401", noModule, noHost, "Error: connect ECONNREFUSED 127.0.0.1:5432"]
      forM_ ["Canton", "LocalNet", "participant", "Ledger API", "JSON API", "Splice"] $ \name ->
        needed "a running Canton node" ("Error: " <> name <> " at localhost:3902 is not running")
      forM_ ["Canton", "LocalNet", "participant", "ledger", "JSON API", "Splice"] $ \name ->
        needed "a running Canton node" ("Error: 14 UNAVAILABLE: no answer from the " <> name)
      forM_ ["6865", "7575", "5001", "5011", "5003", "2901", "2975", "3901", "3975", "4901", "4975"] $ \port ->
        needed "a running Canton node" ("Error: connect ECONNREFUSED 192.0.2.7:" <> port)
      needed "a running Canton node" "Error: the participant at ledger.example.com is unreachable"
      needed "a running Canton node" "Error: Ledger API at ledger.example.com: failed to connect"
      needed "a running Canton node" "Error: could not connect to http://localhost:7575"
      needed "a running Canton node" "Error: couldn't connect to http://localhost:7575"
      needed "a running Canton node" "Error: failed to connect to http://scan.localhost:4000"
      needed "a running Canton node" "Error: http://scan.localhost:4000 is unreachable"
      needed "a running Canton node" "Error: getaddrinfo ENOTFOUND scan.localhost"
      needed "a running Canton node" "Error: connect ECONNREFUSED ::1:5012"
      needed "a running Canton node" "dial tcp [::1]:5012: connect: connection refused"
      needed "a running Canton node" "Command Submit failed: UNAVAILABLE: io exception"
      needed "a fresh ledger" takenParty
      needed "a fresh ledger" "Error: User failure: UNHANDLED_EXCEPTION/Daml.Script.Internal.Questions.UserManagement.Stable.UserAlreadyExists:UserAlreadyExists (error category 9): User already exists: alice"
      needed "a fresh ledger" "Error: User failure: UNHANDLED_EXCEPTION/Daml.Script.Internal.Questions.UserManagement:UserAlreadyExists (error category 9): User already exists: alice"
      needed "a fresh ledger" "Error: 6 ALREADY_EXISTS: USER_ALREADY_EXISTS(10,12207a79): creating user failed, as user \"alice\" already exists"
      needed "a fresh ledger" "Command SetTime failed: INVALID_ARGUMENT: INVALID_ARGUMENT(8,12207a79): The submitted request has invalid arguments: new_time [2024-01-01T00:00:00Z] is before current_time [2024-01-31T00:00:00Z]. Setting time backwards is not allowed."
      needed "Docker" noDocker
      needed "Docker" "dial unix /var/run/docker.sock: connect: no such file or directory"
      needed "Docker" "java.lang.IllegalStateException: Could not find a valid Docker environment. Please see logs and check configuration"
      needed "Docker" "[x] Docker daemon not reachable. Start Docker first"
      needed "Docker" "ERROR: the Docker daemon is not running"
      needed "Docker" "exec: \"docker\": executable file not found in $PATH"
      needed "Docker" "sh: 1: docker: not found"
      needed "Docker" "bash: line 3: docker: command not found"
      needed "Docker" "Error: spawn docker ENOENT"
      needed "Docker" "FileNotFoundError: [Errno 2] No such file or directory: 'docker'"
      needed "a browser" "browserType.launch: Executable doesn't exist at /w/home/.cache/ms-playwright/chromium-1140/chrome-linux/chrome"
      needed "a browser" "Run \"playwright install chrome\""
      needed "a browser" "Error: Could not find Chrome (ver. 131.0.6778.85)."
      needed "a browser" "Error: Could not find Firefox (rev. latest)."
      needed "a browser" "The cypress npm package is installed, but the Cypress binary is missing."
      needed "a browser" "Unable to obtain driver for chrome using Selenium Manager."
      forM_ ["not set", "not defined", "undefined", "not found", "missing", "required", "empty"] $ \unset ->
        needed "credentials" ("Error: environment variable LEDGER_URL is " <> unset)
      needed "credentials" "Error: env vars LEDGER_URL and LEDGER_USER must be set"
      needed "credentials" "Error: missing required environment variable: LEDGER_URL"
      forM_ ["KEY", "TOKEN", "SECRET", "PASSWORD", "MNEMONIC", "CREDENTIAL", "CREDENTIALS"] $ \kind ->
        needed "credentials" ("Error: CANTON_" <> kind <> " is not set")
      needed "credentials" "Error: CANTON_TOKEN is not defined"
      forM_ ["missing API key", "no credentials", "no access token", "no auth token", "no authentication token"] $ \lack ->
        needed "credentials" ("Error: " <> lack)
      needed "credentials" "called `Result::unwrap()` on an `Err` value: NotPresent"
      needed "credentials" "KeyError: 'CANTON_TOKEN'"
      needed "credentials" "fatal: could not read Username for 'https://github.com': terminal prompts disabled"
      needed "credentials" "git@github.com: Permission denied (publickey)."
      needed "credentials" "npm error code E401"
      needed "credentials" "Error response from daemon: authentication required"
      needed "a Python module" noModule
      needed "the network" noHost
      needed "the network" "npm error code EAI_AGAIN"
      needed "the network" "curl: (6) Could not resolve host: api.example.org"
      needed "the network" "socket.gaierror: [Errno -2] Name or service not known"
      needed "the network" "dns error: failed to lookup address information: Try again"
      needed "the network" "Get \"https://api.example.org/v1\": dial tcp: lookup api.example.org on 127.0.0.11:53: no such host"
      needed "the network" "Get \"https://api.example.org/v1\": dial tcp: lookup api.example.org on 127.0.0.11:53: server misbehaving"
      needed "the network" "Error: connect ENETUNREACH 192.0.2.7:443"
      needed "the network" "urllib3.exceptions.NewConnectionError: Failed to establish a new connection: [Errno 101] Network is unreachable"
      needed "the network" "npm error code ENOTCACHED"
      needed "the network" "github.com/acme/ledger@v1.2.0: module lookup disabled by GOPROXY=off"
      needed "the network" "error: unable to update registry: attempting to make an HTTP request, but --offline was specified"
      needed "the network" "Cannot access central (https://repo.maven.apache.org/maven2) in offline mode and the artifact com.acme:b:jar:1.0 has not been downloaded from it before."
      needed "the network" "No cached version of com.acme:b:1.0 available for offline mode."
      needed "a running service" "Error: connect ECONNREFUSED 127.0.0.1:5432"
      needed "a running service" "test/ledger.test.ts: connect ECONNREFUSED 127.0.0.1:5432"
      needed "a running service" "Get \"http://localhost:4000/\": dial tcp 127.0.0.1:4000: connect: connection refused"
      needed "a running service" "Error: connect ECONNREFUSED 2001:db8::1:5012"
      needed "a running service" "ConnectionRefusedError: [Errno 111] Connection refused"
      forM_ (zip inOrder (drop 1 inOrder)) $ \(first, next) ->
        logNeed Offline (next <> "\n" <> first) `shouldBe` logNeed Offline first
      forM_ ["Error: UNKNOWN_TOKEN: instrument not found", "ReferenceError: SIGNING_KEY is not defined", "NameError: name 'SIGNING_KEY' is not defined", "Error: User already exists: alice", "AssertionError: expected 'INTERNAL' to be 'USER_ALREADY_EXISTS'", "FileNotFoundError: [Errno 2] No such file or directory: 'ledger.json'"] $ \own ->
        logNeed Offline own `shouldBe` Nothing

    it "names a fresh ledger where LocalNet refused another build of a package, and no need where the run's own ledger did" $ do
      let refused = "{\"code\":\"KNOWN_PACKAGE_VERSION\",\"cause\":\"Tried to vet two packages with the same name and version: edd5a8d8 (quickstart-licensing v0.0.1) and f0025d19 (quickstart-licensing v0.0.1).\",\"context\":{\"participant\":\"app-provider\"}}"
      logNeed Localnet refused `shouldBe` Just Need{needWhat = "a fresh ledger", needLine = refused}
      logNeed Offline refused `shouldBe` Nothing

    it "names the network where Go, or Python's requests or aiohttp, did not find a host that only has canton in its name" $ do
      let unresolved =
            [ "Get \"https://docs.canton.network/daml\": dial tcp: lookup docs.canton.network on 8.8.8.8:53: dial udp 8.8.8.8:53: connect: network is unreachable"
            , "requests.exceptions.ConnectionError: HTTPSConnectionPool(host='docs.canton.network', port=443): Max retries exceeded with url: /daml (Caused by NameResolutionError(\"<urllib3.connection.HTTPSConnection object at 0x7f0a5c1b9d90>: Failed to resolve 'docs.canton.network' ([Errno -3] Temporary failure in name resolution)\"))"
            , "aiohttp.client_exceptions.ClientConnectorError: Cannot connect to host docs.canton.network:443 ssl:default [Temporary failure in name resolution]"
            ]
      forM_ unresolved (needed "the network")

    it "knows a node's port, LocalNet's or a single node's, in the words of Rust's reqwest, Go, Python's aiohttp and requests, and curl" $ do
      let clients port =
            [ "error sending request for url (http://localhost:" <> port <> "/v2/version)"
            , "dial tcp 127.0.0.1:" <> port <> ": connect: connection refused"
            , "aiohttp.client_exceptions.ClientConnectorError: Cannot connect to host localhost:" <> port <> " ssl:default [Connect call failed ('127.0.0.1', " <> port <> ")]"
            , "requests.exceptions.ConnectionError: HTTPConnectionPool(host='localhost', port=" <> port <> "): Max retries exceeded with url: /v2/version (Caused by NewConnectionError('<urllib3.connection.HTTPConnection object at 0x7f0a5c1b9d90>: Failed to establish a new connection: [Errno 111] Connection refused'))"
            , "curl: (7) Failed to connect to localhost port " <> port <> " after 0 ms: Couldn't connect to server"
            ]
          shown network port = map (fmap needWhat . logNeed network) (clients port)
      shown Offline "3975" `shouldBe` replicate 5 (Just "a running Canton node")
      shown Localnet "3975" `shouldBe` replicate 5 Nothing
      shown Offline "7575" `shouldBe` replicate 5 (Just "a running Canton node")
      shown Localnet "7575" `shouldBe` replicate 5 (Just "a running Canton node")
      shown Offline "8080" `shouldBe` replicate 5 (Just "a running service")
      shown Localnet "8080" `shouldBe` replicate 5 (Just "a running service")

    it "names no need where LocalNet refused a client, though other lines say the refusal again without the address, unless one names another port" $ do
      let refused = "finishConnect(..) failed: Connection refused"
          again = "AnnotatedConnectException: " <> refused <> ": /127.0.0.1:3975\nCaused by: java.net.ConnectException: " <> refused
          database = "connect ECONNREFUSED 127.0.0.1:5432"
      logNeed Localnet again `shouldBe` Nothing
      logNeed Localnet ("com.acme.canton.LedgerException: could not connect\nCaused by: " <> again) `shouldBe` Nothing
      logNeed Localnet ("could not connect (LedgerSpec.scala:22)\n" <> again) `shouldBe` Nothing
      logNeed Localnet (again <> "\n" <> database) `shouldBe` Just Need{needWhat = "a running service", needLine = database}
      logNeed Localnet refused `shouldBe` Just Need{needWhat = "a running service", needLine = refused}

  describe "noLogin" $
    it "has the words of a server that wanted a login, and not those of a variable that is not set" $
      map (matches noLogin) ["fatal: could not read Username for 'https://github.com': terminal prompts disabled", "npm error code E401", "Error: CANTON_TOKEN is not set"]
        `shouldBe` [True, True, False]

  describe "noNetwork" $
    it "has the words of a host that was not found and of a font that a build did not download, and not those of a service that refused, of any other fetch or of a file that is not there" $
      [any (`matches` line) noNetwork | line <- ["Error: getaddrinfo ENOTFOUND api.example.org", "Failed to fetch `Inter` from Google Fonts.", "Error: connect ECONNREFUSED 127.0.0.1:5432", "TypeError: Failed to fetch", "java.io.FileNotFoundException: ledger.json"]]
        `shouldBe` [True, True, False, False, False]

  describe "testsNeed" $ do
    it "reads what a failed cargo test wrote to stderr as a part of its one report" $ do
      let refused = "thread 'main' panicked at 'error sending request for url (http://scan.localhost:4000/registry/holdings/v1/list)', tests/live.rs:70:9"
          separate =
            [ "failures:"
            , "---- holdings stdout ----"
            , "reading the holdings of alice"
            , "---- holdings stderr ----"
            , refused
            , "failures:"
            , "test result: FAILED. 0 passed; 1 failed; 0 ignored"
            ]
      testsNeed 1 (withNeeds Offline (failedReports separate)) `shouldBe` Just Need{needWhat = "a running Canton node", needLine = refused}

    it "takes Rust's Err(NotPresent) for a missing credential where the assertion of a failed test prints it" $ do
      let unset = "  left: Err(NotPresent)"
      testsNeed 1 (withNeeds Offline [ofOne "reads the settings" ["assertion `left == right` failed", unset, " right: Ok(\"devnet\")"]])
        `shouldBe` Just Need{needWhat = "credentials", needLine = unset}

    it "reads no need that was printed after the report of a failed vitest or jest test" $ do
      let refused = "Error: connect ECONNREFUSED 127.0.0.1:3975"
      testsNeed 1 (withNeeds Offline (failedReports [" FAIL  test/codec.test.ts > codec > rounds", "AssertionError: expected '1.0' to be '1.0000000000'", "⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯⎯[1/1]⎯", "⎯⎯⎯⎯ Unhandled Rejection ⎯⎯⎯⎯⎯", refused, "      Tests  1 failed (1)"])) `shouldBe` Nothing
      testsNeed 1 (withNeeds Offline (failedReports ["FAIL test/codec.test.ts", "  ● codec › rounds", "    expect(received).toBe(expected)", "Test Suites: 1 failed, 1 total", "Tests:       1 failed, 1 total", refused])) `shouldBe` Nothing

  describe "ownFailures" $ do
    it "names each failed test that needed nothing the network lacks, with its error, and passes over a report with no error or no name" $ do
      let reports =
            [ ofOne "submits" ["Error: connect ECONNREFUSED 127.0.0.1:3975"]
            , ofOne "stops" []
            , Report{reportTests = 1, reportName = Nothing, reportLines = ["exit status 3"]}
            , ofOne "counts" ["AssertionError: 2 == 3"]
            , ofOne "rounds" ["AssertionError: 1 == 2"]
            ]
          own = ["counts: AssertionError: 2 == 3", "rounds: AssertionError: 1 == 2"]
      ownFailures (withNeeds Offline reports) `shouldBe` own
      ownFailures (withNeeds Localnet reports) `shouldBe` "submits: Error: connect ECONNREFUSED 127.0.0.1:3975" : own

    it "cuts a long name, so that the error stays in sight" $
      ownFailures (withNeeds Offline [ofOne (T.replicate 81 "n") ["AssertionError: 2 == 3"]])
        `shouldBe` [T.replicate 79 "n" <> "…: AssertionError: 2 == 3"]
