# TODO

This file lists what is known to be unfinished, untested, or below the standard set in `docs/design.md`.

Most of the code was first written by fast language models, working from a fixed set of types and interfaces, and was then reviewed by hand. The review concentrated on the parts where a mistake would do the most damage: the writer, the posting policy, the verify job, the model loop, and the code that connects the jobs. It found real defects in every one of those parts (see the last section). Please treat the parts listed under "Not yet reviewed line by line" with corresponding caution.

## Not yet run in the Fund's repository or on Obsidian's test host

Everything in this section builds, and its pure functions have unit tests. Where a part has been run elsewhere, its entry says so.

- **The test environment** (`Sandbox.Session`, `Sandbox.Proxy`, `Sandbox.Localnet`, `Sandbox.Disk`, `Job.Sandbox`). Apart from LocalNet, it has run under Docker and gVisor on a test machine set up as `sandbox/README.md` says. Known gaps:
  - A run's log is cut while it is written, at `container.logMiB` of `config/limits.json` (50 MiB), and other commands' logs at 16 MiB (`Sandbox.Docker.runDockerCapped`). Logs other than the proxy's are still kept outside the session's disk.
  - LocalNet is wired but has never run. A run that needs a node joins a second internal network, the session's *run network*, where only LocalNet's canton, splice and nginx containers are, at fixed addresses (`Sandbox.Localnet.Attach`). Before any run, the probe (`sandbox/localnet/probe.sh`) must show that the three services answer and that Postgres, the host and the internet do not, and provisioning (`provision.sh`) must report the test parties. The run then reads `localnet.env` and starts the loopback forwarders (`forwarders.sh`). Every docker command line and the reading of both scripts' output is tested as text, and a session with its LocalNet runs on a stand-in for Docker (`Sandbox.SessionSpec`); none of it has run against Docker, gVisor or a LocalNet. To check on the first host: that `docker network connect --ip` works for an address outside the network's `--ip-range`, that the forwarders start under gVisor, and how long the probe and provisioning take.
  - Still missing for LocalNet, compared with the prototype: DARs are not uploaded during provisioning; `localnet.env` does not name the Canton version; the checks of every LocalNet container's own settings (no published port, the cgroup parent) are not read back, only the two networks' options are; and the session's deadline does not shorten the waits for the probe and provisioning.
  - Nothing limits what LocalNet's containers write into their own writable layers.
  - The proxy's access log is read after each fetch to name the hosts it refused (`Sandbox.Proxy.Logs.refusedHosts`), and its cache log when it starts, so that no run starts unless Squid checks TLS names (`Sandbox.Proxy.withProxy`). Both are tested against lines that this image's Squid wrote, and sessions on that machine have started on its start line. No session has had a host refused yet. If a later image's Squid words its start line otherwise, every session runs nothing.
  - The limits on a session's total CPU time and downloads (`Sandbox.Session.Usage`) are read only before each step, so one step can take a session past them. The reading of the slice's `cpu.stat` has only been tested against text written by hand.
  - A failed test is read for what the test environment lacks (a node, Docker, a browser, credentials, the network, another service) only in the reports of cargo, `go test`, vitest, jest, pytest, mocha, `node --test` and Maven's surefire (`Sandbox.Output.Reports`). The failed tests of Gradle, ScalaTest and dpm still fail the run whatever they lacked, and so do a `node --test` file that failed outside its tests, whose error node prints apart from its report, and a test in node's TAP output whose need stands only in its error's cause, as after a refused `fetch`, since TAP leaves the cause out. Reports are matched to the counted failed tests by number, so in a log that mixes runners, a report the count does not hold (a vitest or jest test file that failed outside its tests, a go package that failed outside its tests, a second failed test of one go package run without `-v`, a suite of `node --test`) can stand in for a failed test of a runner that is not read. A go test that panicked fails the run whatever it lacked, since go prints the panic after the test's line and not under it.
  - The JDK of a JVM build is one of the image's three (`Sandbox.Plan.Jvm`), 17 for every sbt build and for a build that names Java 8 or 11. Code that uses an API of another one, such as Scala that calls one of Java 21 or Java that imports `javax.xml.bind` from JDK 8, does not compile there, and its run fails as one whose code did not compile.
- **The host commands** (`Host.Admin.*`: `dfreview-host check`, `setup`, `network`, `reap`, `cleanup`, `localnet`). They are a translation of the prototype's shell scripts, which had been run on FTP's host. The commands of the setup steps in `sandbox/README.md`, `check`, `reap` and `cleanup all` have run on a new machine, without LocalNet. The pure parts are tested: the firewall rules, the reading of `iptables` output, the slice limits, the pins, the Docker command lines. The parts that run commands as root are not. Three deliberate differences from the scripts:
  - The images are built with the host's own Nix instead of inside a `nixos/nix` container, since the host needs Nix anyway to install the bot.
  - The session's disk is mounted by the service itself, which runs as root, instead of by a helper script called through `sudo`.
  - `localnet pull` no longer falls back to the GitHub API when a release download fails, and it keeps no log file of its own.
- **The test host service** (`Host.*`, `dfreview-host`). It has run behind TLS on a test machine, and took a plan with the OIDC token that GitHub gave the review workflow of a test repository. The assess and verify jobs accepted the result it signed. It takes only plans of the commit it was built from, which a Nix build from a commit tells it (`nix profile install github:…/<commit>`).
- **Gaps the threat model names** (`docs/threat-model.md`), where this version does less than the prototype:
  - The model key is a stored secret (T10); the prototype used workload identity federation.
  - The writer still depends on 15 pinned packages and on nixpkgs (T9, T28); the prototype's writer ran from a sparse checkout of five files with no packages installed. It is now a package of its own, so the writing jobs build nothing else of the bot.
- **The model passes** (`Agent.*`). The loop has been tested only with a scripted stand-in for the model. No request has been sent to the real API. The loop was compared with the prototype's and rewritten (`docs/review-notes.md`); what remains different is that requests are not streamed, so a very long answer can time out after ten minutes. The tools' answers and their size limits have not been compared with the prototype's. `github_releases` lists up to 999 releases and 999 tags, and answers with an error for a repository with 1,000 or more of either. The prompts were rewritten to match the simplified verdict rules and have not been calibrated.
- **The writer** (`Write.*`, `Board`). It runs in specs on a GitHub in memory (`Write.MainSpec`, `Board.GitHubSpec`). It has never been run with a GitHub App token. Its GraphQL queries for the project board have never been sent to GitHub. The gates' own query for the board (`Gates.Board`) has been sent, but no run has shown its answer for a real board.
- **Event routing** (`Job.Route`). It runs in specs on a GitHub in memory (`Job.RouteSpec`), on payloads of the prototype's fixtures (`test/fixtures/events/`) and as the daily pass, but not against GitHub.
- **The workflows** (`fund/workflows/`). `dfreview-review.yml` has run in a test repository, from its dispatch to the manifest, in the mode `measure`, which posts nothing. `dfreview-events.yml` and the jobs that write have never been run in GitHub Actions. Both files rely on YAML anchors.
- **`nix build`** works locally. An optimized build, with its tests, takes four to six minutes. The workflows build the bot in every job, so they will need a binary cache to be practical.

What has been run: `dfreview review 554 --dry-run` with the model switched off, against the Fund's public repository. This exercised the start, checks, evidence, verify, publish (dry run) and manifest jobs. In a test repository, and with the model off too, the review workflow ran on the same milestone, and then on an issue of that repository, with the repository's name built into the bot in place of the Fund's. That issue delivered two repositories, in Python and Go, and a test host built and tested both.

## Open questions and known differences

- **Model credentials.** The prototype used workload identity federation and stored no API key. This version reads `ANTHROPIC_API_KEY` from the `dfreview-model` environment.
- **The proposal reader agrees with the prototype's on 541 of 553 recorded cases** (`Spec.RealProposalsSpec`, `test/fixtures/proposals/`). `docs/review-notes.md` lists the 12 that differ. Still open in the reader:
  - A link or an image written with a reference (`[text][name]`) keeps its brackets in a criterion's words, because each paragraph of criteria is read without the page's link definitions.
  - The loader (`Spec.loadSpec`) and the removal of hidden text (`Markdown.visible`) have not been compared with the prototype's case by case.
  - The sizes that the reader accepts are bounded only by GitHub's limit on an issue body and by the cap on a fetched file. A text of 32,000 lines takes about 2 s.
- **`cmark-gfm`'s Haskell binding is slow, and should get a bug report.** It takes about 27 µs for each node to copy the tree out of C, about a hundred times what the C parser takes. The reader parses each text once for this reason (`Spec.Page`).
- **The `pcre2` package finds all matches in a time that grows with the square of their number.** 16,000 matches take 1.3 s. `Spec.Sentences` no longer uses a pattern for this reason. The other callers of `Regex.allMatches` and `Regex.allCaptures` on long texts have not been checked.
- **Code written by hand where a library exists.** `Http` decides by hand whether an address is private or loopback, which `iproute` does. `Checks.Url` classifies links by pattern, where `network-uri` could do the parsing. (`Host.Oidc` was the third case and the one that mattered most; it now checks GitHub's token with the `jose` package. `docs/review-notes.md` says what changed.)
- **Regular expressions may be replaced by a parser library.** A pattern with several capture groups is hard to read, most of all where the code takes the groups by position. The code has about 280 patterns in 45 modules, all used through `Dfreview.Regex`. A parser combinator library such as `attoparsec` is being considered in their place. The patterns that the committee writes in `config/gates.yml` would stay regular expressions.
- **The measurement's composition is checked, but from weaker evidence than the prototype's.** `Eval.Composition` holds a Milestone 1 measurement to REQ-2: this grant's own delivery, at least ten scored milestones of other grants outside the held-out issues and the two teams' own milestones, each counted once and from a run that names its starter and that no staff of either team started, at least three of those with a LocalNet run, and no milestone without a second sheet. The starter is the login the run's start recorded, the `--actor` of a local run, and staff are those the Fund's lists name. "A LocalNet run" is read from the run folder: a run on LocalNet in a test-host result that the assess job accepted, which started and ended as a pass or a failure. The prototype had the grader record on the sheet whether the LocalNet steps were needed and run; this version does not ask the grader.
- **The proof that step 1 came first is narrower than the prototype's.** The reveal takes a comment on GitHub that holds step 1's sha256 and was posted or last edited before the reveal, and step 2 records its address and time (`Eval.Sheet.Publication`). The prototype took only comments in the Fund's organization, recorded who posted it, and had the grader publish the hash of what the reveal recorded as well. The scorer does not read the comment again, so a step 1, step 2 and reveal hash rewritten together pass it; only the public comment shows the change.
- **A requested run needs no line of the delivery that tells a reader to run it.** The prototype held every requested run to a cited line of a file at the delivered commit. Here the checks are these: a script must be a file of the repository, a make target must have a rule in the root Makefile, and the other templates take only listed flags. `docs/extraneous.md` (entry 16) says why, and what would change it.
- **Gate sources are shown as inline code rather than links.** Only the sources of confirmed claims and the review's own run are linked.
- **Absence claims have an undocumented blind spot.** A claim that a name appears nowhere in the code (`NAME_AT_REF` with `present: false`) searches only text files outside `node_modules`, `target`, `dist`, `build` and `vendor`. The comment says that the bot searched the text files, but not which folders it skipped.
- **The "cc" comment is detected by exact text.** On a rerun, the writer avoids posting a duplicate only if the text is identical.
- **The manifest's outcome is misleading for a run without the model and for a dry run.** It records `could-not-finish`.
- **The gates are not run under a cutoff.** A measurement with a cutoff now reads the issue's title, body and comments as they were then (`Dfreview.AsOf`), and leaves out what it cannot read at that time. The gates read the issue as it is now, so such a measurement runs none.
- **The marks export lacks some of the prototype's fields.** `dfreview marks --jsonl` leaves out those that `docs/calibration.md` lists, and it prints to standard output where the prototype merged the marks into a file.
- **The randomness beacon's BLS signature is not verified.** `eval/METHOD.md` describes what is checked instead.
- **The prompts have not been edited for clarity.** They keep some of the prototype's unusual phrasing (for example "carries a Met"). Edit them together with the first calibration round, since any change to a prompt needs a fresh evaluation score.
- **The wording of the bot's comment has been edited only in a few places.** Most of it follows the prototype, and some sentences are still awkward.

## Planned design change: model calls instead of English keyword patterns

This change is separate from parity with the prototype and comes after it: both versions decide these things by keyword, so the comparison in `docs/comparison.md` does not depend on it.

Several parts of the code decide what a piece of English means by matching keywords with regular expressions. This is brittle: a grantee who writes "shipped" where the pattern expects "released" is read differently. These should become model calls that return structured output (JSON with a schema), which the code then parses and checks. Patterns that match structure (links, commit hashes, versions, Party IDs, Markdown) stay as they are. So does `Verify.Wording`, because its list of banned words in the bot's own output is the specification.

The candidates, grouped by the job they run in:

- **Reading the proposal** (`Spec.Labels`, `Spec.Scope`; checks job, which holds no model key). This covers which labels and headings mean deliverables, acceptance criteria or something else, and which milestones a criterion's wording makes it apply to ("each milestone", "by Milestone 2", "the Milestone 4 adoption gate").
- **Evidence signals** (`Evidence.Signals.*`, `Evidence.Kinds`; evidence job, which holds the key). This covers criterion conditions (security, preparation, publishing a version), the kind of evidence (deployed, wallet, audit, load test, "on request"), "remaining" or "todo", integration words and the negation window.
- **Check rules** (`Checks.Report` delivery-claim words, `Checks.Names` "variable/env", `Checks.Links` "closed" or "superseded" beside a pull request, `Checks.Usage` nouns of a count, `Checks.Versions` the word npm and the words before it; checks job).
- **Deferred or changed work** (`Evidence.Artifacts.deferralWords`; evidence job).

Decided (not yet started):

- The calls run in a new "interpret" job before checks. It holds the model key and writes `interpretations.json`; the checks and evidence jobs read that file, and the verify job and the evaluation replay it. The checks job stays without a key.
- Without a model, each affected item reads "not decided" with the reason shown. The regexes are removed, not kept as a fallback.
- These calls get their own limit of USD 2 per review. The change needs a fresh evaluation score afterwards, since it alters what the bot reads.

## From the comparison with the prototype

`docs/comparison.md` compares this version with FTP's prototype feature by feature. Items it raises that are not listed elsewhere in this file:

- **The plan for all of this** is `docs/parity-plan.md`. `docs/extraneous.md` argues why the dropped features stay dropped, and marks three as arguable: the gates-only refresh, the comparison with the code at grant approval, and the cited line of a requested run.
- **Phase A of the plan is written and tested as pure code, and waits for its first runs:** the LocalNet wiring, five more run templates for demo steps (`cargo_run`, `daml_build`, `sbt_task`, `make_target`, `repo_script`), variables of a project's own set from `localnet.env`, the measurement's composition check, the issue's title and body under a cutoff, and AT-TRACE from the commit GitHub records for a linked Actions run. Reading the proposal's criteria (A6) is the planned move to model calls above.
- **First end-to-end runs,** each worth more than further reading of the code: the writer and the board with an App token on a test repository, a session with a LocalNet, and the events workflow in a test repository. Record the GitHub GraphQL answers seen there as test fixtures for `Board.GitHub`, `Gates.Board` and `Gates.Facts`.
- **`pr_state`.** Give the agent a pull request's state at the cutoff again, through a GitHub reader among its sources.
- **Cost reports.** The proposal's re-scope rule needs monthly totals of model spend and builds; the prototype produced them (`stats.ts`, `limits.ts`), this version does not.
- **Provenance of measured runs.** The prototype imported each measured run from the Fund workflows' artifacts and checked their digests and the test host's signature, so the grader could trust that a run happened as recorded. Decide with the grader whether the Milestone 1 measurement needs this.

## Below the standard of docs/design.md

- Twenty modules are still over 250 lines: `Evidence.Artifacts` (494), `Job.Checks` (401), `GitHub` (335), `Eval.Commands` (320), `Write.Main` (318), `Job.Start` (305), `Checks.Delivered` (290), `Sandbox.Localnet.Attach` (289), `Sandbox.Docker` (287), `Trigger.Decision` (280), `People` (271), `Gates.Board` (270), `Checks.Attestations` (268), and seven that are within ten lines of the limit. Thirteen others came under the limit in the last round, most of them by moving declarations into new modules.
- The writer keeps its own `@mention` reader (`Write.Check.liveMentions`) beside `Markdown.mentions`. This is deliberate: it is an independent second check in the process that holds the App's token, and it errs towards finding mentions.
- Records are built with field names throughout `src` wherever fields share a type or there are three or more of them, parsers included. A few two-field records whose fields have different types (`Artifact`, `Published`, `PushAnswer`, `Workspace`, `Sender`) are still built positionally. The tests still build many records positionally (`Mapping`, `RunEntry`, `Criterion`, `Target`, `ReportComment`, `IssueRef`, `MilestoneScore`, `Link`, `PullFile` and others, about 150 places in 30 specs).

## Defects fixed during review

These are recorded so that a reader knows what kinds of mistakes to look for in the unreviewed parts.

- `Job.Verify` wrote the comment without the marker and the state line, so the posting policy would have rejected every comment.
- `Job.Evidence` wrote the wrong record to `evidence.json` and never set the `stop` output.
- `Agent.EvidencePass` loaded the knowledge pack through a function whose body was `error`.
- `Agent.Loop` never counted tool calls, so the limit on tool calls had no effect.
- `Job.Investigate` and `Job.Assess` never added the cost of a pass to the running total, so the passes did not share one cost limit.
- `Workspace` tried to rename the first folder of an unpacked archive across file systems. It now unpacks next to the destination and renames the result into place.
- `Gates.Facts.readOpenPulls` sent one request for every open pull request. It now sends one GraphQL query per hundred pull requests.
- `Registry.packagePath` rejected every crate name and every PyPI name.
- `Post.Policy.filterLinks` and the code that writes the comment disagreed about how a link is written. `filterLinks` has been replaced by `linkProblems`, which parses the finished comment the way GitHub would and reports any link that is not allowed.
- The blocks of the comment were joined without blank lines, so separate paragraphs ran together.
- `Sandbox.Proxy` started the proxy on the session's internal network only, so it could reach nothing, and wrote its certificate and key to files that Squid's configuration does not read. The proxy is now created on the egress network and connected to the session's network.
- `Sandbox.Localnet.loadVersions` could not parse `versions.json` at all, so the sandbox job failed before it started. It also looked for the compose files in the bot's repository, where only the pins are.
- `Job.Sandbox` ran nothing unless an undocumented variable, `DFREVIEW_RUN`, was set.
- Containers and networks carried no labels and were not in the slice, so neither the reaper nor the slice's limits applied to them. A run's folder was created so that the container's user could not write to it, and nothing limited a session's disk.
