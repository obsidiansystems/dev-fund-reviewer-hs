# Notes for a second review

These are the decisions and changes from the review of December 2026 that a second reader should check most carefully. Each item names the files involved.

## Changes in behaviour

- **A delivery that does not compile now fails its run** (`Sandbox.Output.classify`). Compiler errors are recognised by pattern for Rust, TypeScript, Java, Kotlin, Scala, Go, Daml and Python. A project that needs a newer toolchain than the image has stays "unverified". A Node build step's exit code is read from a marker line, because the tests run after a failed build. Check the patterns against real logs.
- **The champion gate's order of rules** (`Gates.Champion.decide`). A champion's comment after the report now counts before someone else's board move raises a flag, as the module's documentation always said. The move credited is the one that began the milestone's current stay in the endorsed columns (`entryMove`).
- **The vote gate's extra conditions** (`Gates.Vote.conditionHolds`). `opened_before_delivery_report` and `open_on_proposal_pr` were listed in `config/gates.yml` but never evaluated; they now are. An unknown condition name makes the gate "unknown" instead of being ignored.
- **Delivered repositories** (`Checks.Repos.deliveredRepos`). Only links into code count now, and never the Fund's own repository. Before, a link to some other project's issue made that project a delivered repository.
- **Links into the Fund's repository** (`Checks.Url`, `Checks.Links`). `classifyLink` no longer skips them, so attestations posted as comments on Fund issues are checked. The link check skips Fund links itself.
- **A group of checks that throws** (`Job.Checks.readChecks`) now gives one unverified check instead of disappearing.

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
