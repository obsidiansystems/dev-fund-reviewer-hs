# Notes for a second review

These are the decisions and changes from the review of December 2026 that a second reader should check most carefully. Each item names the files involved.

## Changes in behaviour

- **A delivery that does not compile now fails its run** (`Sandbox.Output.classify`). Compiler errors are recognised by pattern for Rust, TypeScript, Java, Kotlin, Scala, Go, Daml and Python. A project that needs a newer toolchain than the image has stays "unverified". A Node build step's exit code is read from a marker line, because the tests run after a failed build. Check the patterns against real logs.
- **The champion gate's order of rules** (`Gates.Champion.decide`). A champion's comment after the report now counts before someone else's board move raises a flag, as the module's documentation always said. The move credited is the one that began the milestone's current stay in the endorsed columns (`entryMove`).
- **The vote gate's extra conditions** (`Gates.Vote.conditionHolds`). `opened_before_delivery_report` and `open_on_proposal_pr` were listed in `config/gates.yml` but never evaluated; they now are. An unknown condition name makes the gate "unknown" instead of being ignored.
- **Delivered repositories** (`Checks.Repos.deliveredRepos`). Only links into code count now, and never the Fund's own repository. Before, a link to some other project's issue made that project a delivered repository.
- **Links into the Fund's repository** (`Checks.Url`, `Checks.Links`). `classifyLink` no longer skips them, so attestations posted as comments on Fund issues are checked. The link check skips Fund links itself.
- **A group of checks that throws** (`Job.Checks.readChecks`) now gives one unverified check instead of disappearing.
- **Evidence signals** (`Evidence/Signals/*`). The 978-line module was split into Facts, Conditions, Report and Kinds without changing what it does, and then three defects were fixed. The condition "a criterion names what a program prints" never held, because its pattern was ported with `"\b"` (a backspace character) for a word boundary. A check in `namedVersion` matched its pattern against the empty string and so did nothing; it was removed. A full commit hash at the end of a sentence was not recognised, because a following full stop was treated as part of a file name; this affected both `namedVersion` and the pin artifacts.
- **Links to other Fund issues** (`Evidence.Artifacts.stateOf`). These were meant to count as "cannot be opened by this review", but a type mix-up (`readMaybe` into `Maybe Int`) made the test always fail. They are now marked unreachable directly.
- **`usageSources`** counts only amounts of Canton Coin as usage numbers, as the prototype did. Whether it should also look at counts of users is a question for the checklist's owners.
- **Lowering the sent-back confidence** (`Eval.Draw.stratumOf`). METHOD section 5 lets the plan lower the sent-back stratum to medium confidence. The port compared for equality, so a medium plan would have dropped every high-confidence issue. It now admits that confidence or higher.
- **Lines on the grader's sheets** (`Eval.Sheet.shortText`) deleted newlines instead of turning them into spaces, which joined words. Runs of white space now become one space. The reveal hash now covers the flags as step 2 records them (sorted, without repeats).
- **The scorer** (`Eval.Score`) keeps the prototype's flag rule: a missing checklist item flags an accepted milestone whether or not it would stop the review. The prototype's measurement also tracked unrevealed milestones, the LocalNet composition and Fund-workflow provenance; the port does not (see `docs/comparison.md`).
- **Line numbers in `read_file` and `read_run_log`** (`Agent.Tools.Read`). A range was numbered from 1 rather than from its first line, so the model would cite the wrong lines and its claims would be refused. These tools also used the 60-line limit meant for claims, although they described a 400-line limit. They now number lines as in the whole text, read up to 400 lines, and stop at the end of the text.
- **Data blocks** (`Agent.Tools.Read.dataBlock`). Only web pages and Scan answers were wrapped. The report, the issue body, the proposal, files, search hits and logs now are too. Text inside a block that starts `<data` or `</data` is shown as `&lt;data`, so a grantee cannot close the block early. Check the origins (`team`, `code`, `log`, `web`, `scan`) against the prompts.
- **`pr_state` was removed.** It always answered with an error. The prototype's version read a pull request's state at the cutoff; adding it back needs a GitHub client in the agent's sources.
- **Comments under a cutoff** (`Dfreview.AsOf`, used by `Job.Checks`). A comment posted before the cutoff and edited after it was read as it is today; only a note said so, and the note claimed the edit was not read. Such a comment is now read at its last revision by the cutoff, from GraphQL's `userContentEdits`, and left out with a note when that revision cannot be read. `Comment` gained `commentNodeId` for this. The cabal file now makes missing record fields an error, since a new field otherwise only warns. The gates still read every comment.

## The sandbox planner rewrite

`Sandbox.Plan` and every planner in `Sandbox/Plan/` were rewritten. Planners now return a `LangPlan` of command lists, and `Sandbox.Plan` assembles the two shell commands in one place. Things to check:

- **Bugs the old code had**, each fixed: phase 2 never `cd`'d into `/w/src`; the configuration files that `heldFiles` lists were restored in phase 2 but never moved aside in phase 1; the Daml plan never set `DPM_HOME` or the SDK's `PATH`, and never ran `dpm install` for another SDK; Gradle's fetch-only run would fail because no init script allowed an empty test filter; Gradle and sbt were never told about the proxy; Yarn and corepack shims were put on the `PATH` before they existed; a queued run took the first language's fetch even when the template was for another language; the comment showed a mangled command; the Python plan pip-installed every declared dependency at the top level; a Rust toolchain pin's components and targets were read and then ignored.
- **TOML is now parsed with `toml-parser`** (`Dfreview.Toml`), and `multi-package.yaml` with `yaml`, instead of hand-written readers. `toolchainPin` refuses any `[toolchain]` key other than channel, components, targets and profile, which keeps the refusal of `path`.
- **Proxy host groups** now come from the planner (`langSources`) instead of being guessed from substrings of the command. Check that each planner names every group it needs: sbt names `sbt` and `maven`; Yarn names `npm` and `yarn`.
- **The Daml SDK list** now comes from `sandbox/images.json` (`imagesDamlSdks`) instead of being assumed.
- **A plan can now skip a run with a reason** (`plannedSkip`), for example Daml SDK 2. A run with no test command stops after phase 1 and passes if the download worked.

None of this has run in a container. The commands are tested only as text.

## The host commands

`Host.Admin.*` replaces the shell scripts. `EgressSpec` runs `apply`, `remove`, `inputDropUp` and `inputDropDown` against stand-in `iptables` and `docker` scripts, which shows the chains end up right. Nothing else there has run as root. Most worth a careful read: `Daemon.editDaemonJson` (it edits Docker's settings), `Disk` (it mounts and unmounts as root), and `Iptables.inputDrop` (its reading of the filter table is a security judgement).
