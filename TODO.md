# TODO

This file lists what is known to be unfinished, untested, or below the standard set in `docs/design.md`.

Most of the code was first written by fast language models, working from a fixed set of types and interfaces, and was then reviewed by hand. The review concentrated on the parts where a mistake would do the most damage: the writer, the posting policy, the verify job, the model loop, and the code that connects the jobs. It found real defects in every one of those parts (see the last section). Please treat the parts listed under "Not yet reviewed line by line" with corresponding caution.

## Not yet run against real systems

Everything in this section builds, and its pure functions have unit tests. None of it has been run end to end.

- **The test environment** (`Sandbox.Session`, `Sandbox.Proxy`, `Sandbox.Localnet`, `Sandbox.Disk`, `Job.Sandbox`). It has never been run against Docker and gVisor. Known gaps:
  - A run's log is cut while it is written, at `container.logMiB` of `config/limits.json` (50 MiB), and other commands' logs at 16 MiB (`Sandbox.Docker.runDockerCapped`). Logs are still kept outside the session's disk.
  - A delivered repository's archive is read up to 150 MB, but nothing limits how large it unpacks to (`Workspace`); the prototype refused an archive that unpacked to more than 2 GB.
  - The test host does not check that its own checkout is clean and at the commit the Fund pins before it takes a plan; the prototype did.
  - LocalNet is only started. The session does not yet connect the LocalNet's services to a separate network for the test container, pass their host names to it (`networkHosts` is always empty), check what the container can reach (`sandbox/localnet/probe.sh`), create test parties (`provision.sh`), or start the loopback forwarders (`forwarders.sh`). Until then a test container on LocalNet joins LocalNet's own network, where it can also reach Postgres. These three scripts are the only shell left in `sandbox/`; they run inside containers.
  - Nothing limits what LocalNet's containers write into their own writable layers.
  - The proxy's access log is read after each fetch to name the hosts it refused (`Sandbox.Proxy.refusedHosts`), but the line format has only been tested against lines written by hand, not against Squid's own output. The session also does not check that Squid started with TLS name inspection.
  - The session's total CPU time and download volume are not limited; only each container and each step are.
- **The host commands** (`Host.Admin.*`: `dfreview-host check`, `setup`, `network`, `reap`, `cleanup`, `localnet`). They are a translation of the prototype's shell scripts, which had been run on FTP's host. The translation has not been run on any host. Its pure parts are tested: the firewall rules, the reading of `iptables` output, the slice limits, the pins, the Docker command lines. The parts that run commands as root are not. Three deliberate differences from the scripts:
  - The images are built with the host's own Nix instead of inside a `nixos/nix` container, since the host needs Nix anyway to install the bot.
  - The session's disk is mounted by the service itself, which runs as root, instead of by a helper script called through `sudo`.
  - `localnet pull` no longer falls back to the GitHub API when a release download fails, and it keeps no log file of its own.
- **The test host service** (`Host.*`, `dfreview-host`). It has not been run behind TLS or with a real GitHub OIDC token. It keeps its queue of plans in memory, so a restart loses them.
- **Gaps the threat model names** (`docs/threat-model.md`), where this version does less than the prototype:
  - No global daily cap on runs across all issues (T2); the prototype had `DFREVIEW_MAX_RUNS_PER_DAY`.
  - The model key is a stored secret (T10); the prototype used workload identity federation.
  - The writing jobs build the whole bot with Nix before minting the App token (T9, T28); the prototype's writer ran from a sparse checkout of five files with no packages installed. A writer built as its own small Nix output with few dependencies would narrow this.
  - The start does not rebuild the run count from the run history when the bot comment's state cannot be used (T4).
- **The model passes** (`Agent.*`). The loop has been tested only with a scripted stand-in for the model. No request has been sent to the real API. The prompts were rewritten to match the simplified verdict rules and have not been calibrated.
- **The writer** (`Write.*`, `Board`). It has never been run with a GitHub App token. The GraphQL queries for the project board have never been sent to GitHub. The same is true of the GraphQL queries in `Gates.Board` and `Gates.Facts.readOpenPulls`.
- **Event routing** (`Job.Route`). It has not been run on a real event payload or as the daily pass.
- **The workflows** (`fund/workflows/` and `.github/workflows/ci.yml`). They have never been run in GitHub Actions. They rely on YAML anchors.
- **`nix build`** works locally. An optimized build, with its tests, takes four to six minutes. The workflows build the bot in every job, so they will need a binary cache to be practical.

What has been run: `dfreview review 554 --dry-run` with the model switched off, against the Fund's public repository. This exercised the start, checks, evidence, verify, publish (dry run) and manifest jobs.

## Open questions and known differences

- **Model credentials.** The prototype used workload identity federation and stored no API key. This version reads `ANTHROPIC_API_KEY` from the `dfreview-model` environment.
- **The proposal reader accepts too much.** On issue 554 it treated "Estimated delivery: Month 1.5" and "Estimated effort" as deliverables, because the bullets in that section have no label. This is left for the planned move to model calls (below) rather than another keyword pattern.
- **The Milestone 1 measurement does not check its own composition** (REQ-2 in `docs/requirements-m1.md`). The scorer counts correct lines, but does not check that the measured runs include this milestone's own delivery and at least ten milestones from other grants outside the held-out 20, as the prototype did. It also does not count unrevealed milestones or whether the LocalNet steps were run.
- **AT-TRACE reads only the posted log.** The prototype also accepted the commit that the CI job's own record gives for the run.
- **Gate sources are shown as inline code rather than links.** Only the sources of confirmed claims are linked.
- **Absence claims have an undocumented blind spot.** A claim that a name appears nowhere in the code (`NAME_AT_REF` with `present: false`) searches only text files outside `node_modules`, `target`, `dist`, `build` and `vendor`. The comment does not say so.
- **The "cc" comment is detected by exact text.** On a rerun, the writer avoids posting a duplicate only if the text is identical.
- **The manifest's outcome is misleading for a run without the model.** It records `could-not-finish`.
- **A measurement still reads the issue's body and title as they are now.** Comments edited after the cutoff are now read at their last revision before it (`Dfreview.AsOf`), and left out when that revision cannot be read. The prototype also read the body's revision and the title the issue had at the cutoff.
- **Marks cannot be exported.** `dfreview marks` prints counts only; the prototype also wrote a `marks.jsonl` file.
- **The randomness beacon's BLS signature is not verified.** `eval/METHOD.md` describes what is checked instead.
- **The prompts have not been edited for clarity.** They keep some of the prototype's unusual phrasing (for example "carries a Met"). Edit them together with the first calibration round, since any change to a prompt needs a fresh evaluation score.
- **The wording of the bot's comment has been edited only in a few places.** Most of it follows the prototype, and some sentences are still awkward.

## Planned design change: model calls instead of English keyword patterns

Several parts of the code decide what a piece of English means by matching keywords with regular expressions. This is brittle: a grantee who writes "shipped" where the pattern expects "released" is read differently. These should become model calls that return structured output (JSON with a schema), which the code then parses and checks. Patterns that match structure (links, commit hashes, versions, Party IDs, Markdown) stay as they are. So does `Verify.Wording`, because its list of banned words in the bot's own output is the specification.

The candidates, grouped by the job they run in:

- **Reading the proposal** (`Spec.Sections`, `Spec.Criteria`, `Spec.Scope`; checks job, which holds no model key). This covers which headings mean deliverables, acceptance or payment, phrases like "each milestone", and schedule bullets that are taken as deliverables (issue 554).
- **Evidence signals** (`Evidence.Signals.*`, `Evidence.Kinds`; evidence job, which holds the key). This covers criterion conditions (security, preparation, publishing a version), the kind of evidence (deployed, wallet, audit, load test, "on request"), "remaining" or "todo", integration words and the negation window.
- **Check rules** (`Checks.Report` delivery-claim words, `Checks.Names` "variable/env"; checks job).
- **Deferred or changed work** (`Evidence.Artifacts.deferralWords`; evidence job).

Decided (not yet started):

- The calls run in a new "interpret" job before checks. It holds the model key and writes `interpretations.json`; the checks and evidence jobs read that file, and the verify job and the evaluation replay it. The checks job stays without a key.
- Without a model, each affected item reads "not decided" with the reason shown. The regexes are removed, not kept as a fallback.
- These calls get their own limit of USD 2 per review. The change needs a fresh evaluation score afterwards, since it alters what the bot reads.

## From the comparison with the prototype

`docs/comparison.md` compares this version with FTP's prototype feature by feature. Items it raises that are not listed elsewhere in this file:

- **The plan for all of this** is `docs/parity-plan.md`. `docs/extraneous.md` argues why the dropped features stay dropped, and marks two as arguable: the gates-only refresh and the comparison with the code at grant approval.
- **Runs for demo steps.** Five of the prototype's run templates are missing (`cargo_run`, `make_target`, `repo_script`, `dpm_build`, `sbt_task`), so the bot can run a team's demo only when it is a Node script. The proposal requires demo steps.
- **Required for Milestone 1 and missing,** in order of importance: LocalNet wiring (above, under the test environment), the measurement's composition check (REQ-2, under open questions), and the issue's body and title under a cutoff (under open questions). The proposal's three LocalNet milestones cannot be measured until the first is done.
- **First end-to-end runs,** each worth more than further reading of the code: the evidence and investigate passes against the real model, the writer and the board with an App token on a test repository, one session on a gVisor host, and the two workflows in a test organisation. Record the GitHub GraphQL answers seen there as test fixtures for `Board.GitHub`, `Gates.Board` and `Gates.Facts`.
- **`pr_state`.** Give the agent a pull request's state at the cutoff again, through a GitHub reader among its sources.
- **Cost reports.** The proposal's re-scope rule needs monthly totals of model spend and builds; the prototype produced them (`stats.ts`, `limits.ts`), this version does not.
- **Provenance of measured runs.** The prototype imported each measured run from the Fund workflows' artifacts and checked their digests and the test host's signature, so the grader could trust that a run happened as recorded. Decide with the grader whether the Milestone 1 measurement needs this.
- **The wording check and look-alike characters.** The prototype folded look-alike characters before matching banned words; this version does not (T13). Folding with Unicode NFKC before matching would cover most of it cheaply.

## Below the standard of docs/design.md

- Several modules are still over 250 lines: `Evidence.Artifacts` (494), `Eval.Score` (460), `Job.Checks` (397), `Agent.Tools.Read` (395), `Sandbox.Output` (382), `Board.GitHub` (368), `Eval.Draw` (364), `Evidence.Signals.Kinds` (357), `Agent.Loop` (357) and `Config` (356). The natural split of `Eval.Score` (the Milestone 1 line score in a module of its own) needs the agreement rules moved into a third module first, since the summary refers to the line totals.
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
