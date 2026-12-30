# Plan to reach parity with the prototype

`docs/comparison.md` classifies every feature of FTP's prototype as required by the proposal, worth having, or extraneous. This page is the plan for everything in the first two classes that the Haskell bot lacks or does less well. `docs/extraneous.md` argues the third class.

Sizes are rough: **S** is about a day and up to 150 lines, **M** is a few days and up to 500 lines, **L** is a week or more. "Proof" is what shows the item is done.

## Order of work

1. Phase A, the requirements of Milestone 1 that were missing. Nothing else matters if these are not done.
2. Phase B, the first runs against real systems. These have begun in a test repository, on a test machine and on Obsidian's test host (see Status), and they find more defects than any further reading.
3. Phase C, protections the prototype had. C1 to C4 should be done before the Security SIG reads `docs/threat-model.md`.
4. Phase D, measurement and reporting. The Milestone 1 measurement does not need D1. The rest is wanted before Milestone 3.
5. Phase E, a differential test against the prototype. It runs alongside everything else.

## Status

Phase A is written. A1 to A5 are in the code with unit tests of their pure parts. A1, A5 and four of A2's templates (`cargo_run`, `daml_build`, `make_target` and `repo_script`) have been used in dry runs, and A4 in measurement runs. A3 has run once, in a rehearsal of the measurement on issue 554. The template `sbt_task` has not run yet. A6 is tested against the output of the prototype's own reader. The list below says how each item was done, where that differs from the plan:

- **A1:** done as planned in `Sandbox.Localnet.Attach` and `Sandbox.Localnet.Provision`, apart from the limit on LocalNet's own writable layers, which is still open. Added: a requested run on LocalNet can give variables of the project's own the values of `localnet.env`. A1 has run on a test machine for the first three deliveries of one project, written in Rust, and on Obsidian's test host for the first of them. The Daml, TypeScript and JVM deliveries of its proof are still to run.
- **A2:** the five templates are in. A requested run with arguments is held to a cited line by its words only (`docs/extraneous.md`, entry 16).
- **A3:** `Eval.Composition`. Whether LocalNet steps ran is read from the run folder, not asked of the grader.
- **A4:** done. The gates are still not run under a cutoff, since they read the issue as it is now.
- **A5:** done, for the run as a whole: the commit and result GitHub records for a linked Actions run.
- **A6:** done by comparing the two readers. (The move to model calls, which this item used to name, is a separate change that comes after parity.) The prototype's reader was run on every text that its own tests and fixtures give it, and its output is the expected result of `Dfreview.Spec.RealProposalsSpec`. The first comparisons found large differences: 18 of 36 real milestones, and then 160 of 515 short cases. Adding rules one at a time did not close them, so the reader was rewritten to follow the prototype's rules one for one, over `cmark-gfm`'s tree. Now 35 of 36 real cases agree, all 392 short milestones agree, and 108 of 123 short issue bodies agree. The other 16 are listed with their reasons (`test/fixtures/proposals/differences.json`).

Phase C is mostly done. `docs/review-notes.md` describes each change:

- **C1:** done (`Trigger.History`), with simpler counts than the prototype's: every dispatched run of the day counts against the limit on all issues, and, when an issue's own run count is rebuilt, every run of the issue that the daily pass did not start.
- **C2:** done. The plan's `start.json` already named the bot's commit, but nothing set it. The Nix build now tells each program its commit, and the host takes only plans of its own.
- **C3:** done with the `tar` and `zlib` libraries (`Workspace.Archive`), with a limit on the number of entries as well.
- **C6:** done, and more strictly than planned: after Unicode's compatibility decomposition, a sentence with a letter outside ASCII is refused, other than in a name between backquotes, so no table of look-alike letters is needed.
- **C9:** done (`Host.Queue.Store`).
- **C4:** done. The writer is the package in `writer/`: 21 modules and 15 packages, built alone by the writing jobs (`nix build .#writer`). To get there, the types the writer reads were moved out of `Types.Artifacts` into `Types.Writes`, and the `/wrong` command out of `Marks` into `Marks.Command`.
- **C7:** the limits on a session's total CPU time and download volume are done (`Sandbox.Session.Usage`). Both are read before each step, and nothing more starts once one is reached. Of the session's logs, only the proxy's are kept on its disk.
- **Open:** C5 (model access without a stored key) and C8 (the check that Squid inspects TLS names). Until C8's request through the proxy is made, a session runs nothing unless Squid's start line shows that it checks TLS names (`Sandbox.Proxy.withProxy`).

Of Phase B, what can be checked without keys was checked: the GraphQL texts against GitHub's schema, the workflows with `actionlint`, the model loop against the prototype's loop and the SDK's types, and the reading of event payloads on the prototype's ten payload fixtures. B1 was done in dry runs on three past milestones, issues 554, 478 and 468. Of B2, the writer has posted and edited its comment, posted the cc comment and set the Status in a test repository with a board of its own (`TODO.md`, the writer). Of B3, sessions have run for every language on a test machine, and for every one but Haskell on Obsidian's test host. Of B4, both workflows have run in a test repository, with the model off and on, and without a binary cache. A test host on a test machine, and then Obsidian's, took its plan with GitHub's own token and built and tested a delivery of two repositories, one in Python and one in Go. Later reviews there had the model and Obsidian's test host together.

Of Phase D, D2 is done but for the fields that `docs/calibration.md` lists, and D3 is done with the download left to a person: `dfreview costs` adds up the manifests that `gh` has downloaded (`docs/deploy.md`).

Phase E is done for four parts, each by recording what the prototype does on the inputs its own tests use: the reader of proposals (551 cases, 535 agree and 16 are listed), the model loop (read side by side), the reader of test counts (330 logs, all agree after a rewrite that started from 173) and the event payloads (10). Of the code checks, the evidence signals and the gates, only the results of dry runs on twelve past milestones have been compared (`docs/review-notes.md`). Still to compare in the same way as those four parts, in the order in which a difference would matter most: the code checks (AT-ATTEST and AT-TRACE first), the evidence signals, the planners of the test environment, what a failed log means (`Sandbox.Output.classify`), the gates, the tools the model calls, and the hidden-text check.

## Phase A: required by the proposal

"Now" and "To do" below are the plan as it was written. Status says what has been done since.

### A1. LocalNet for runs that need a node (L)

- **Proposal:** "Steps that need a node run there against a LocalNet with test parties." Milestone 1 needs three measured milestones whose LocalNet steps the bot ran.
- **Now:** `Sandbox.Localnet` starts the pinned compose tree and nothing more. A test container on LocalNet joins LocalNet's own network and can reach Postgres.
- **To do, in `Sandbox.Localnet` and `Sandbox.Session`:**
  1. Create a second internal network for the test container, and connect to it only the services a team's code may reach (the validator's Ledger API and JSON API, Scan, the wallet and auth endpoints). Postgres stays off it.
  2. Fill `networkHosts` with those services' names and pass them to the container.
  3. Run `sandbox/localnet/probe.sh` in a throwaway container on that network, and refuse the session if it reaches anything outside the list.
  4. Run `provision.sh` to create the test parties, parse its output into a record, and write the `localnet.env` file the test container reads.
  5. Start `forwarders.sh` so that code that expects `localhost` ports finds them.
  6. Limit what LocalNet's containers write to their own layers (a storage option per service, or a size-limited volume).
- **Proof:** on the test host, one run each for a Daml, a TypeScript and a JVM delivery that needs a node; the probe's refusals tested by adding Postgres to the network on purpose.
- **Depends on:** B3 (a host).

### A2. Runs for demo steps (M)

- **Proposal:** "The bot follows the team's build, test and demo steps and links the logs", and the abstract's "builds, tests and runs the delivered code".
- **Now:** eight templates (`NodeScript`, `CargoTest`, `CargoBuild`, `GoTest`, `Pytest`, `DamlTest`, `MavenTest`, `GradleTest`). The prototype had thirteen. Missing: `cargo_run`, `dpm_build`, `make_target`, `repo_script` and `sbt_task`. Only `NodeScript` can run a team's demo, so "runs" is met for Node projects only. `docs/comparison.md` did not flag this until now.
- **To do:** add the five templates to `Types.Sandbox.RunTemplate`, `Sandbox.Templates` (checked arguments: a target or script name that exists in the delivered tree at the delivered commit, no shell characters) and the planners. `repo_script` and `make_target` run a team's own script, so their argument check is the security-relevant part: the script must be a path inside the tree, and the template passes no arguments from the model beyond an allowed list.
- **Proof:** `Sandbox.TemplatesSpec` cases for each template's refusals; a real run of each in B3.
- **Note:** question 26 of `docs/committee-questions-m1.md` (is an example that exits 0 enough for Met?) only matters once this exists.

### A3. The measurement checks its own composition (M)

- **Proposal:** Milestone 1 is measured "on this milestone's own delivery and on at least 10 milestones from other grants outside the held-out 20", at least 3 of which need a LocalNet. REQ-2.
- **Now:** `Eval.Score.m1Totals` counts correct lines over whatever runs it is given.
- **To do:** a pure `Eval.Composition` module that takes the measured runs, the ledger and the sandbox results and returns the problems: own delivery absent; fewer than ten other-grant milestones; a measured issue that is held out or belongs to either team; fewer than three milestones with a LocalNet run that passed its fetch and ran its steps; milestones on the grader's sheet that were never revealed. `dfreview eval score --m1` refuses to print a pass while the list is not empty. This is also the first step of splitting `Eval.Score`.
- **Proof:** unit tests for each problem; the prototype's `eval/score.ts` cases as the reference.

### A4. The issue's body and title under a cutoff (S)

- **Proposal:** "the bot sees the issue only up to the team's delivery comment."
- **Now:** `Dfreview.AsOf` reads comments at their revision before the cutoff, but the body and title as they are today.
- **To do:** read the issue's `userContentEdits` for the body, and its renamed-title events for the title, in the same GraphQL query. Leave the body out, with a note, when its revision cannot be read. Make the gates read the same view.
- **Proof:** `AsOfSpec` cases with recorded GraphQL answers.

### A5. AT-TRACE reads the CI job's record (S)

- **Requirement:** REQ-4.
- **Now:** the check reads only the log text the team posted.
- **To do:** when the report links a GitHub Actions run or job, read its `head_sha` from the API and use it as the commit the log belongs to. The posted text then only has to supply the test names.
- **Proof:** `Checks.AttestationsSpec` with a recorded run answer.

### A6. Reading the proposal's criteria as the prototype does (M)

- **Proposal:** "it checks every acceptance criterion in the approved proposal."
- **Before:** the first version of this reader read schedule and payment bullets as deliverables (issue 554), and no test compared the two readers.
- **Done:** every text that the prototype's tests give to its reader was recorded, and the prototype's reading of each is the expected result of this reader's test (`test/fixtures/proposals/README.md` says how the files are made). The reader was rewritten until the two agreed. `docs/review-notes.md` says what changed, which 16 cases still differ and why, and which small rules were not carried over.
- **Not covered:** the loader that fetches the proposal and words the notes (`Spec.loadSpec`), and the function that takes out what a reader does not see, were not compared case by case.
- **Separate from parity:** replacing the wording rules with model calls (`TODO.md`). Both readers decide by keyword which milestones a criterion applies to. That change would improve on both, so it comes after this comparison.

## Phase B: first runs against real systems

The prototype's advantage is that it has met real data. These four runs close most of that gap. Each one should end with recorded answers saved as test fixtures, so that the GraphQL and REST parsers are tested against what GitHub really sends.

| | Run | Needs | What it proves |
|---|---|---|---|
| B1 | The evidence, investigate and assess passes on three past milestones in `measure` mode | A model key | The loop, the tools, the prompts, the cost ceiling, and above all the evidence pass, whose tools did nothing before review |
| B2 | `dfreview-write` and the board against a test repository and a test project | A test GitHub App | `Write.*`, `Board.GitHub`, the state line, the cc comment, the read-back |
| B3 | One session per language on a host with Docker and gVisor | A host | The planners, the proxy and Squid's log format, the log cap, the disk, the reaper, `Host.Admin.*` as root |
| B4 | Both workflows in a test organisation, with a binary cache | B1 to B3 | The YAML anchors, the digests between jobs, OIDC to the host, build time per job |

## Phase C: protections the prototype had

| | Item | Size | What to do | Threat |
|---|---|---|---|---|
| C1 | Read the run history | M | A `Trigger.History` module that lists today's runs of `dfreview-review.yml` from the Actions API (the start job gains `actions: read`). It serves two purposes: a global daily cap across all issues, and rebuilding an issue's run count when the bot comment's state cannot be used. A run over the global cap is refused with a status line; the daily pass picks the report up later, so no deferred state is needed. | T2, T4 |
| C2 | The host checks its own commit | S | Add the pinned commit to the plan (it is then covered by the plan's digest in the OIDC audience). The host refuses a plan whose commit differs from the one it was built from. This needs no reading of the Fund's workflow file. | T30 |
| C3 | A limit on unpacked archives | S | Count bytes while unpacking in `Workspace` and stop at 2 GB. | T18 |
| C4 | A smaller writer build | M | A package of its own for `dfreview-write`, with its own cabal file and flake output, built alone in the writing jobs. Measured: the writer and everything it imports are 26 of the bot's 250 modules (about 4,000 lines) and 15 packages (`aeson`, `aeson-pretty`, `crypton`, `http-client`, `http-client-tls`, `http-types`, `pcre2`, `text`, `bytestring`, `containers`, `vector`, `time`, `directory`, `filepath`, `optparse-applicative`); it needs none of `cmark-gfm`, `jose`, `warp`, `yaml`, `tar` or the others. Half of the 26 modules are the types of every artifact (`Types.*`), which the writer imports through `Types.Artifacts` and mostly does not use. So the work has two steps: give the writer the types of only what it reads (the comment to post, the reaction, the board decision), and then move it and what is left into the package. This cannot match the prototype's writer with no dependencies at all; the remaining exposure is those packages and nixpkgs. | T9, T28 |
| C5 | Model access without a stored key | M | Port the prototype's workload identity federation step to the three model jobs and to `Agent.Model.modelFromEnv`. Check the provider's current documentation first. | T10 |
| C6 | Look-alike characters in the wording check | S | Fold the bot's sentence with Unicode NFKC and strip format characters before matching banned words. This covers most of what the prototype's confusables table did, in a few lines. | T13 |
| C7 | Session-wide limits | M | Total CPU time per session (from the cgroup's `cpu.stat`, checked between phases) and download volume per session (from the proxy's access log, which already records sizes). Keep logs on the session's disk. | T25 |
| C8 | Check that Squid inspects TLS names | S | After the proxy starts, request an unapproved name through it from the probe container and require a refusal. | T22 |
| C9 | A queue that survives a restart | S | Write each accepted plan to the host's state folder and reload on start. | — |

## Phase D: measurement and reporting

| | Item | Size | What to do |
|---|---|---|---|
| D1 | Provenance of measured runs | M | `dfreview eval import`: download a run's artifacts from the Fund's workflow, check each against the digest in the job's outputs and the sandbox result against the test host's key, and record the run id. Use a ZIP library. Milestone 1 does not need the import, because the grader, or someone outside both teams whom the grader names, starts the runs on other grants' milestones (`eval/METHOD.md`). |
| D2 | Marks export | S | `dfreview marks --jsonl`, one line per mark, in the prototype's `marks.jsonl` format so that existing calibration notes still apply. |
| D3 | Cost and run reports | M | `dfreview costs --month`: totals of runs, builds and model spend from the manifests of that month's runs (the same artifact reader as D1). The proposal's re-scope rule needs these numbers. Question 24 decides the limits. |
| D4 | `pr_state` for the agent | S | A tool that answers a pull request's state at the cutoff. It can ask GitHub's API as `list_changes` does. |
| D5 | The beacon's BLS signature | S or L | S if a maintained BLS12-381 library is in nixpkgs: verify the round's signature against drand's public key. If none is, keep the two-relay check and record in `eval/METHOD.md` how anyone can verify the round with drand's own client. Do not port the prototype's hand-written pairing. |

## Phase E: a differential test against the prototype

Much of the prototype's extra code encodes cases FTP met on real milestones. The cheapest way to find the ones that matter is to run both bots, with the model off, on the twelve backtest issues that `eval/exclusions.json` lists under `backtest` and on every milestone used for calibration, and compare:

- the criteria each reads from the proposal;
- each code check's status, rule by rule;
- the gates' levels;
- the evidence checklist's item states;
- the sandbox plan for each delivered repository.

Each difference is either a defect here, a defect there, or a deliberate change, and gets one line in `docs/review-notes.md`. This also tests the claim in `docs/extraneous.md` that the dropped defences rarely change an outcome: where a dropped feature does change one on real data, that is evidence to bring it back.

The test-count readers and the README-settings check, where the prototype seemed most likely to know more, have both been compared. The readers agree on all 330 recorded logs. On the READMEs that both bots read on the twelve milestones, the settings check (`Checks.Names`) gave the prototype's result for every name that the prototype checks, but for two (`docs/review-notes.md`).

## Not planned

- Parity for anything `docs/extraneous.md` lists.
- The prototype's test suite. New tests come from recorded real answers (Phase B) and from differences found in Phase E.
- Milestone 2 features (the headless browser, the code and security review). The prototype has only a file format for them.
