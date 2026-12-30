# The test host

The test host builds and tests the code that a milestone delivers. It then signs the result, so that the other jobs of a review can trust it.

The host is a single Linux machine. It runs one service, `dfreview-host`, and it runs the builds and tests in Docker containers isolated with gVisor.

The host holds exactly one secret: the Ed25519 key that it signs results with. It holds no GitHub credential and has no access to the model.

A review's `sandbox` job sends the host a *plan*: the commits to build, the package versions the delivery report claims, and the test runs that the model asked for. The host installs the claimed versions of each registry (npm, crates.io, PyPI) into an empty project, one version of each package, in one run per registry. The plan never contains shell commands; the host works out the commands itself. Each plan arrives with a short-lived GitHub Actions OIDC token. The token's audience contains the SHA-256 hash of the plan, which ties the token to that plan and nothing else. The host runs one plan at a time.

## How a run is isolated

All runs of one review share a *session*. A session has:

- **A disk of a fixed size.** It is an ext4 file system inside a file, mounted for the session. A run that fills it gets "no space left on device" and cannot fill the host's disk. Such a run is unverified, unless it ended cleanly. The folder of a run is removed when the run ends, before the next one starts.
- **An internal network.** It has no route out, and the host has no address on it.
- **A proxy.** It is the only container that is also on the *egress network*, which does have a route out. The proxy lets through HTTPS connections to those package sources in `egress/approved-hosts.json` that the session's runs need, and refuses everything else. Firewall rules on the host limit the egress network to DNS and to port 443 at public addresses.

Each run is two containers from the same image, with a third between them when its packages take long to build. All run under gVisor, as an unprivileged user, with no capabilities and a read-only root file system.

1. The first container clones the repository, or makes the empty project, and downloads dependencies, through the proxy. Git reads the ssh addresses of GitHub as https there, the only protocol the proxy lets through. The container holds no account, so it gets public packages only.
2. The second container builds, tests and runs with no network at all. A run of a Daml package's scripts that the model asks for starts a Canton sandbox in this container, which ends with it. Any other run that needs a node is instead on the session's *run network*, a second internal network that three services of the session's LocalNet join; see below.

The container between the two has no network either. For a Haskell project it builds the packages that the first one downloaded, and for a Daml project the packages that `dpm build --all` builds, so that a long build does not take the time of the tests. What it leaves undone, the second container builds. Any other run has no such container.

The review builds projects of Node, Rust, Python, Go, Daml, Maven, Gradle, sbt and Cabal. The image has one GHC and no Stack, so a Haskell project that does not allow this GHC is left unverified, and one that has only the files of Stack gets no run.

The tests of a Rust project run with `--all-features` when a workflow of its repository tests all packages with it, and not only on nightly Rust. Without such a workflow they run without it, since not every project builds with all features at once.

When a package of a Rust workspace does not build, cargo tests none of the others. When the project has a `Cargo.lock`, which names its packages, the review then tests these in another run without that package, and once more when a second package stops that run too. Such runs take the places that the delivery's own runs leave free.

The image has Daml's `dpm` and not the older `daml` assistant. When a review runs a script of a repository whose Daml packages pin no SDK 2.x, the second container makes a small `daml` that hands its words on to `dpm`. A Daml package that the review does not test, such as one under `vendor`, is built first when one that it tests takes its DAR. A DAR that a package takes from another git repository or from a registry is downloaded in the first container, with `dpm install package`. A build that needs one from a host that is not approved is unverified.

Every container is in the systemd slice `dfreview.slice`, whose limits cap what all runs together may use. Every container and network carries labels with its session and the session's deadline. A session removes everything it made when it ends. If the service is killed first, the *reaper*, which a timer runs every five minutes, removes what is left once the deadline is 15 minutes past.

## The commands

The same program that runs the service also sets up, checks and cleans the host, and starts a LocalNet like a review's for a person to enter. These commands replace the shell scripts of the prototype, so that the code that runs as root is typed, tested and reviewed like the rest of the bot.

| Command | What it does |
|---|---|
| `dfreview-host` | Runs the service. |
| `dfreview-host check` | Inspects the host and reports anything that is missing. It changes nothing. |
| `dfreview-host setup <part>` | Sets up one part of the host: `runsc`, `kvm`, `slice`, `network`, `images`, `units`, `localnet` or `service`. `all` runs every part except `service`, then `check`. |
| `dfreview-host network up\|down\|show` | Applies, removes or prints the egress network and its firewall rules. A systemd unit runs `up` each time Docker starts. |
| `dfreview-host reap [--dry-run]` | Removes what sessions past their deadline left behind. |
| `dfreview-host cleanup sessions\|all` | Removes every session's resources now; `all` also removes the units, the egress network and the images. |
| `dfreview-host localnet pull <version>` | Downloads a pinned LocalNet version and checks it against its pins. |
| `dfreview-host localnet pin <version> --checkout <dir>` | For maintainers: writes the pins of a new version into a checkout, for review. |
| `dfreview-host localnet open <version> [--minutes <n>]` | Starts a pulled version as a review does, for a person to enter, and prints how to enter it. It goes after `<n>` minutes, 60 by default, or on Ctrl-C. |
| `dfreview-host keygen <file>` | Makes a signing key, or reads an existing one, and prints its public entry. |

Every command except `check`, `keygen` and `reap --dry-run` must be run as root. None of them restarts Docker. A change to Docker's settings is backed up, validated, and applied with a reload; afterwards the command checks that Docker is the same process and that no other container on the host was restarted.

## Setting up a host from scratch

The machine must be x86-64, since the bot and its images build for nothing else. Step 3 installs gVisor with `apt`, so the machine must run Debian or Ubuntu, or have gVisor's `runsc` already. Run these steps as root. The setup needs about 50 GB of free disk without LocalNet, and a session reserves another 30 GiB while it runs (`diskGiB` in `config/limits.json`).

1. Install Docker 26 or newer. Do not use the snap package.
2. Install Nix. A new installation has flakes switched off, so add the line `experimental-features = nix-command flakes` to `/etc/nix/nix.conf`. Then install the bot from its flake into root's profile: `nix profile install github:<owner>/<repository>/<commit>`. Take the commit that the Fund's workflows name in `REVIEWER_SHA`, since the service refuses the plans of any other. This provides `dfreview-host`, together with the settings and pins of that commit. To install another commit later, first remove this one from the profile (`nix profile remove`), since Nix refuses a second package with the same files.
3. Install gVisor: `dfreview-host setup runsc`. On bare metal with `/dev/kvm`, also run `dfreview-host setup kvm`.
4. Create the slice: `dfreview-host setup slice`. The limits it writes suit a machine with 16 CPUs and 64 GiB of memory. On a smaller machine, write `/etc/systemd/system/dfreview.slice` yourself with lower limits; the setup keeps a slice that exists.
5. Create the egress network: `dfreview-host setup network --input-drop 1`. The option records this host's choice about one extra firewall rule, which drops what the egress network sends to the host itself. Choose `0` only if the host's owner allows no rule outside Docker's `DOCKER-USER` chain.
6. Build the two container images: `dfreview-host setup images`. It prints the image ids. `dfreview-host check` then looks for the images `sandbox/images.json` of the installed commit pins: by their ids, or under their tags with their identities, as on Docker's containerd image store.
7. Install the maintenance units: `dfreview-host setup units`.
8. If reviews will use LocalNet, run `dfreview-host setup localnet`.
9. Run `dfreview-host setup service`. This creates `/etc/dfreview/host.env` from the example file, generates the signing key at `/etc/dfreview/host-key`, installs the systemd unit, and prints the key's public entry. It does not start the service.
10. In `/etc/dfreview/host.env`, set `DFREVIEW_HOST_AUDIENCE` to the value of the variable with the same name in the Fund's repository. The value in the example file is a placeholder. The service takes plans only from the repository that `DFREVIEW_HOST_REPOSITORY_ID` and `DFREVIEW_HOST_OWNER_ID` name there. The example file holds the ids of the Fund's repository and its owner. On a host that has served a test repository, set both to those and restart the service.
11. Publish the key. Open a pull request against the bot's repository that adds the printed entry (`id` and `publicKey`) to the `keys` list in `config/test-host.json`. Reviews ignore this host's results until the Fund's workflows use a commit that lists the key. Install that commit on the host too (step 2).
12. Start the service: `systemctl enable --now dfreview-host.service`. Its log (`journalctl -u dfreview-host.service`) names the commit that it was built from, and gives the reason for each plan that it refuses.
13. Put a TLS reverse proxy in front of the service. The service listens on the loopback port named in its settings. The proxy must forward `/v1/plans`, `/v1/plans/<id>` and `/v1/plans/<id>/logs/<name>`, and let a request of 8 MiB through.
14. Run `dfreview-host check`.

## Changing the images

The images are defined by the flake in `nix/`. After changing it, a maintainer runs `dfreview-host setup images --record sandbox/images.json` from a checkout, on a machine with Nix and Docker's classic image store, whose ids are the SHA-256 of each image's configuration, and commits the new ids and identities. Each host then installs that commit and runs `dfreview-host setup images`.

## Replacing the signing key

The key is generated once and is never repaired in place. The service refuses to start if the key file is readable by the group or by others, because the key may already have been copied. To replace a key, generate a new file with `dfreview-host keygen <file>`, publish its public entry as in step 11, point `DFREVIEW_HOST_KEY_FILE` at the new file, and restart the service.

## Contents of `sandbox/`

| Path | Contents |
|---|---|
| `host/` | The systemd units, and `dfreview-host.env.example`, which sets the variables that a host needs. Others that the service reads, such as `DFREVIEW_RUNTIME`, `DFREVIEW_PROXY_DNS` and `DFREVIEW_LOCALNET_DIR`, have defaults. |
| `egress/` | The proxy's configuration template and the list of package sources that downloads are allowed to reach. |
| `localnet/` | The pinned versions of the Splice LocalNet: for each, its images by digest and the checksums of its compose files. Also the bot's compose override, and three shell scripts that run inside containers (see below). |
| `nix/` | The Nix flake that builds the two container images. |
| `images.json` | The tag, id and identity of each of the two images. Test runs start containers from the image Docker has under that id, or under that tag with that identity. |

### The remaining shell scripts

Three scripts in `localnet/` are still shell: `probe.sh`, `provision.sh` and `forwarders.sh`. Each runs *inside* a sandbox container, where the only tools are those of the run image (`bash`, `curl`, `jq`, `socat`). They cannot be part of `dfreview-host`, because that program is deliberately absent from the containers that run delivered code.

## A run that needs a node

A session starts at most one LocalNet, on a network of its own (`10.232.N.0/24`). No run joins that network. The session makes a second internal network, the run network (`10.233.N.0/24`, bridge `dfrlrN`), and connects LocalNet's `canton`, `splice` and `nginx` containers to it at `.11`, `.12` and `.13`. Postgres and the web UIs stay on LocalNet's own network. Docker gives a run an address from the upper half of the run network only.

Before any run on it, two containers of the run image run on the run network under gVisor (`Dfreview.Sandbox.Localnet.Attach`):

1. `probe.sh` checks that the three services answer, and that Postgres, the network's gateway, the host and the internet do not. If any check fails, no run uses the LocalNet, and each run that asked for one is reported as not run. Its output is kept as `localnet-probe.log`.
2. `provision.sh` creates the test parties, gives Canton Coin to those with a wallet and uploads one package. If any of this fails, no run uses the LocalNet either, not even one that does without the package. Its output is kept as `localnet-provision.log`.

A run on LocalNet then gets a read-only folder at `/dfr/localnet` with `localnet.env` (the endpoints, the party ids, the users of the test parties, the tokens and the name of the uploaded package) and `forwarders.sh`. Its command starts the forwarders and exports the variables first. gVisor keeps loopback inside each sandbox, so `localhost:3901` reaches LocalNet only because a forwarder in the run's own container listens there.

LocalNet has no identity provider. `forwarders.sh` also answers on port 3980 as a token endpoint: a client that fetches its token with client credentials gets the token of LocalNet's admin user, whatever id and secret it sends. `localnet.env` names the address, an id, a secret and the audience (`LOCALNET_TOKEN_URL` and the variables beside it), so that a requested run can give them to the names the project's tests read. A step that needs a login in a browser, or a token signed by a key the project checks itself, still lacks what it needs.

The package that provisioning uploads is `quickstart-licensing`, from Canton's example application [cn-quickstart](https://github.com/digital-asset/cn-quickstart). The tests of an SDK need contracts to create, and some create those of this package, which a LocalNet does not have. The run image holds its DAR, built from cn-quickstart's sources at a pinned commit, and provisioning uploads it to the participants of the app provider and the app user. `LOCALNET_LICENSING_PACKAGE` gives its name, `#quickstart-licensing`. A participant refuses a second package of the same name and version (`KNOWN_PACKAGE_VERSION`), so a step that uploads a project's own build of this one, for example with another SDK, fails for a reason that is not the project's. When its log has the participant's own words for the refusal, the record of such a run says that it needs a fresh ledger.

Provisioning uploads no other DAR. A run has the admin token (`LOCALNET_ADMIN_TOKEN`), with which the project's own test or script uploads the DARs it needs. A step that only tells a person to deploy a DAR by hand is not carried out. No line of a log is read as a missing DAR, so a test that fails for want of one stands as a failed test, in a requested run as in a delivery's own run that runs once more on LocalNet.

No port of a review's LocalNet is open outside its session, and the session is deleted at its end. To look at one, start the same on a host that is set up, with `dfreview-host localnet open 0.9.4`. It prints the command that enters the container where a run's commands run, with the same tools, addresses, parties and tokens. There `dpm` is not on the `PATH`. It is at `/opt/dpm/<version>/bin/dpm`. The LocalNet goes after an hour, or on Ctrl-C. Until then its CPU time counts towards the limit of a review that the host runs.

Sessions with LocalNet 0.9.3 have run on a test machine and on Obsidian's test host as this section describes, with the upload of the package on the test machine only. There it has also run with 0.6.11 and 0.9.4, and the live tests of an SDK used the package on all three. The pure parts have unit tests: the pins, the reading of what `probe.sh` and `provision.sh` print, and every Docker command line. `dfreview-host localnet pull` has run on both, `localnet pin` on the test machine and `localnet open` on Obsidian's test host. See `TODO.md` in the repository root.

## What ran on Obsidian's test host

The bot was built there with Nix. After every session but the one that was killed, no container, network, volume or folder was left.

| What was tried | What came of it |
|---|---|
| `dfreview-host setup units`, `reap` and `check`, with the images there already | `reap` found nothing to remove, and `check` ended with `ready`. |
| One run in each language but Daml and Haskell, on public projects that belong to no milestone | The tests of Go (1), Python (762), Node.js with Yarn 4 (128), Rust (1,165) and Java with Maven (2) passed. The commands of Kotlin with Gradle and Scala with sbt exited 0. |
| Dry runs of issues 313 and 478 with the model off, for Daml, npm and pnpm | Of issue 313, the 100 tests of the Daml packages passed, npm built the website, and the tests of two npm projects passed (87 and 234). Of issue 478, 1,407 tests run by pnpm passed, the record says which package did not compile, and npm built two templates. |
| A test phase, seen from inside | It ran on gVisor's kernel as user 1000, with no capability, no network, no Docker socket and no secret. It could not write to `/etc`, `/usr` or `/opt`, change a file's owner or mount a file system. |
| The same phase, seen from the host | Its container ran under `runsc` in the slice, with a read-only root, no capability, no new privileges, 8 GiB of memory, 4 CPUs and 4,096 processes. The session's proxy ran as an unprivileged user, with 512 MiB of memory. |
| The egress network | Port 443 of the internet answered. Port 80, a cloud's metadata address and the host's own SSH did not. |
| A fetch that asked for a web page, a bare address, that metadata address and a package registry that its project does not use | The proxy refused them, and the run's record names them. |
| A runtime other than gVisor's, and one that Docker does not have | No run started, and the records say why. |
| Limits that one run can reach, each lowered until a run did: memory, processes, the session's disk, the time of a step, a log's length | A run that a limit stopped is unverified, and its record gives the reason. At the limit of processes it says only that the command did not end cleanly, with a line of its log. A log is cut at its limit, and the run goes on. |
| Limits on all runs of a review together, lowered in the same way: their time, how many of them the model may ask for, CPU time, downloads | The runs left did not start, and each record says why. The run whose fetch reached the limit of downloads did not go on to its command. |
| LocalNet 0.9.3, with the repository of issue 554 | Two runs on LocalNet passed, with 23 and 5 tests, of which 20 and 4 only printed that they skipped their work. Two runs without a node passed too. |
| The same, with an address of the host put on the run network on purpose | The probe failed at the gateway. The two runs on LocalNet did not start, and their records say so. The two without a node passed. |
| The same as at first, once more | All four runs passed again. |
| `dfreview-host localnet open`, once until its minutes were over and twice until Ctrl-C | The command that it prints entered the container. The JSON Ledger API of the three participants answered there, and so did the token registry. |
| `dfreview-host reap`, after a session was killed | It removed the two containers, the network and the folder that were left. |
| A dry run of issue 554 with the model, its builds and tests on this host | The comment lists three runs with their logs: the repository's own `cargo test` (100 tests passed, 28 of them only printed that they skipped), and the two that the model asked for, the tests with every feature (113 and 29) and the live tests on LocalNet (23 and 20). The model cost USD 4.84. |
| The service, as a systemd unit | It listens on the machine itself only, behind a TLS proxy that forwards the paths of step 13. A request from outside without a token got 401, and one for a plan that nobody sent 404. `config/test-host.json` lists its key. |
| A review on GitHub, in a test repository with the model off | Its sandbox job sent the plan with the token that GitHub gave it. The tests of a Python project (762) and a Go project (1) passed, and the assess and verify jobs accepted the result that the host signed. |
| Reviews on GitHub in that repository with the model on | In three reviews the host ran the tests of both projects, and in one of them two more runs that the model asked for. In a measurement run it made six runs of the project of issue 554, three of them on LocalNet: an example, and two with 23 and 5 tests, of which 16 and none only printed that they skipped their work. All six passed. The jobs accepted every signed result. |
