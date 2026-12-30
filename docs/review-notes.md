# Notes for a second review

These are the decisions and changes from the review of December 2026 that a second reader should check most carefully. Each item names the files involved.

## Changes in behaviour

- **A delivery that does not compile now fails its run** (`Sandbox.Output.classify`). Compiler errors are recognised by pattern for Rust, TypeScript, Java, Kotlin, Scala, Go, Daml, Haskell and Python. A project that needs a newer toolchain than the image has, or a C library that it lacks, stays "unverified". The exit code of a Node or Cabal build step is read from a marker line, because the tests run after a failed build. Check the patterns against real logs.
- **The champion gate's order of rules** (`Gates.Champion.decide`). A comment by the champion after the report is now considered before a board move by someone else raises a flag, as the module's documentation always said. The move that gets credit is the first one that a champion made in the milestone's current stay in the endorsed columns (`stayMoves`).
- **The vote gate's extra conditions** (`Gates.Vote.conditionHolds`). `opened_before_delivery_report` and `open_on_proposal_pr` were listed in `config/gates.yml` but never evaluated; they now are. An unknown condition name makes the gate "unknown" instead of being ignored.
- **Delivered repositories** (`Checks.Repos.deliveredRepos`). Only links into code count now, and never the Fund's own repository. Before, a link to some other project's issue made that project a delivered repository. When the only link into a repository's code points at lines of a file, the report is taken to quote it, and the repository is not the delivery unless the proposal or the issue names it or its owner is tied to the grant. When none of these is the delivery, a link to a site on GitHub Pages stands for the repository that publishes it, if its owner or the issue's title ties that repository to the grant.
- **Links into the Fund's repository** (`Checks.Url`, `Checks.Links`). `classifyLink` no longer skips them, so attestations posted as comments on Fund issues are checked. The link check now skips Fund links itself, except for two: it opens a comment and says who posted it and when, and it says whether the pull request that the report calls its amendment to the proposal was merged.
- **A group of checks that throws an exception** (`Job.Checks.readChecks`) now gives one unverified check instead of disappearing.
- **Evidence signals** (`Evidence/Signals/*`). The 978-line module was split into Facts, Conditions, Report and Kinds without changing what it does, and then three defects were fixed. The condition "a criterion names what a program prints" never held, because its pattern was ported with `"\b"` (a backspace character) for a word boundary. A check in `namedVersion` matched its pattern against the empty string and so did nothing; it was removed. A full commit hash at the end of a sentence was not recognised, because a following full stop was treated as part of a file name; this affected both `namedVersion` and the pin artifacts.
- **Links to other Fund issues** (`Evidence.Artifacts.stateOf`). These were meant to count as "cannot be opened by this review", but a type mix-up (`readMaybe` into `Maybe Int`) meant the test never succeeded. They are now marked unreachable directly.
- **`usageSources`** counts as usage numbers what the checklist's EC-17 says one counts: accounts (users), Canton parties and transactions. It reads them sentence by sentence as MS-CLAIM reads its counts (`Checks.Usage.sentencesCounting`). It used to count amounts of Canton Coin, which are payments. A link, or a party or update ID, on a number's line is its source; a video is not.
- **Lowering the sent-back confidence** (`Eval.Draw.Pool.stratumOf`). The draw's plan can lower the sent-back stratum to medium confidence (`planMinConfidence`). The port tested for equality, so a medium plan would have dropped every high-confidence issue. It now admits that confidence or higher.
- **Lines on the grader's sheets** (`Eval.Sheet.shortText`). Newlines were deleted instead of being turned into spaces, which joined words. Runs of white space now become one space. The reveal hash now covers the flags as step 2 records them (sorted, without repeats).
- **The scorer** (`Eval.Score`) keeps the prototype's flag rule: a missing checklist item flags an accepted milestone whether or not it would stop the review. The prototype's measurement also tracked unrevealed milestones, the LocalNet composition and Fund-workflow provenance. The port now tracks the first two (`Eval.Composition`) and not the third (see `docs/comparison.md`).
- **Line numbers in `read_file` and `read_run_log`** (`Agent.Tools.Read`). A range was numbered from 1 rather than from its first line, so the model would cite the wrong lines and its claims would be refused. These tools also used the 60-line limit meant for claims, although they described a 400-line limit. They now number lines as in the whole text, read up to 400 lines, and stop at the end of the text.
- **Data blocks** (`Agent.Tools.Common.block`). Only web pages and Scan answers used to be wrapped. Now the report, the comments of other accounts, the issue's title and body, the items, the proposal, files, paths, search hits, logs, tags, versions, the code checks' words, claim summaries, claim quotes and the test host's reason why a run did not start or did not pass are wrapped too. Any `<data` or `</data` inside a block is shown as `&lt;data`, so a grantee cannot close the block early. Check the origins (`team`, `another account`, `code`, `log`, `web`, `scan`, `test-host`, the code checks' "the bot's checks, which may quote the delivery", and the claims' "the bot's reading of the source, which may quote it") against the prompts.
- **`pr_state` was removed.** It always answered with an error. The prototype's version read a pull request's state at the cutoff; the agent's tools can ask GitHub's API now, so little code would bring it back.
- **Comments under a cutoff** (`Dfreview.AsOf`, used by `Job.RequirementsCollection`). A comment posted before the cutoff and edited after it used to be read as it is today. Only a note said so, and the note wrongly claimed that the edit was not read. Such a comment is now read at its last revision before the cutoff, from GraphQL's `userContentEdits`, and is left out with a note when that revision cannot be read. `Comment` gained `commentNodeId` for this. The cabal file now makes a missing record field an error, since a new field would otherwise only produce a warning. The gates are not run under a cutoff, since they read the issue as it is now.
- **Hosts the proxy refused** (`Sandbox.Proxy.Logs.refusedHosts`, `Sandbox.Session.Run.startPhase`). `phaseRefused` was always empty. Each fetch now reads the lines that the proxy's access log gained while it ran (runs go one at a time, so they belong to that fetch), and names the hosts Squid denied or whose TLS name it would not tunnel. Such a host is the cause of a failed fetch only when the log of that fetch shows no error. A fetch that ended well now passes even if a host was refused along the way; before, it would have been "unverified" if refusals had ever been recorded. The parsing is tested on lines that the proxy image's Squid wrote (`Sandbox.Proxy.LogsSpec`).
- **Logs are cut while they are written** (`Sandbox.Docker.runDockerWithEnv`, `copyCapped`). A command's output used to go straight to its log file and was cut only when read back, so an endless build could fill the disk. Output and errors now share a pipe, which a thread copies into the file up to a limit. The rest is read and dropped. The limit is `container.logMiB` of `config/limits.json` for a run's phases and 16 MiB for other host commands. Logs are read back as lenient UTF-8, since a cut or binary output can leave invalid bytes, on which the old `TIO.readFile` would have thrown.
- **The evidence pass had no working tools** (`Agent.EvidencePass`). Every tool it offered the model answered `null` and did nothing, so the pass could only spend its budget and never finish; the evidence check then fell back to code alone. It now uses the investigate pass's tools (`read_milestone`, `read_report`, `get_code_checks`, `read_page`, `record_claim`), so its claims are checked the same way, and three of its own: `set_evidence`, `drop_ask`, and a `finish` that is refused while a criterion that needs evidence has no status. This is the most important fix of the review. The evidence pass has since run end to end with the model in dry runs and in reviews in a test repository.
- **The first pass lost a fact without a word when no verdict cited it** (`Agent.Tools.Decide.finishClaimsTool`). Of its claims the comment shows only those that a verdict or a heads-up cites. The first `finish` of that pass now names the others, and asks to put what a claim shows into an item's reason only where the item's words name it. The next `finish` ends the pass, whatever is left. In a pass that has reached a limit the first one does, as in the runs pass and the refute pass.
- **`read_page` opens no address outside GitHub that the model makes up** (`Agent.Tools.Read.pageRefusal`). It used to open any address the model asked for. Now the address must be https and appear whole in the issue, the proposal, the delivery report, the grantee's other comments, another account's comment before the report or a page already read, and it may not be another issue, pull request or discussion of the Fund's repository (which, in a measurement, could show how that milestone was judged). The prototype had the same rule without the grantee's other comments and those of other accounts. Since then the pages and raw files of any repository on GitHub other than the Fund's and the bot's own open too, so that the model can look wherever an item would stand, such as in Canton's own repositories. So does an address that a delivered file already read gives, or to which a page already read links. `record_claim` takes a quote only from a page that this rule opens (`Agent.Tools.Decide.unopenedPage`). Under a cutoff `read_page` does not open the review's own issue either, since its page shows what was written later (`Verify.Sources.sourcesAsOf`).
- **Only gVisor runs delivered code** (`Sandbox.Docker.runtimeRefusal`, `Sandbox.Session.runSession`). `DFREVIEW_RUNTIME` was used as given, so `runc` would have run a team's code with only the host's kernel in the way. A session now opens only on `runsc` or `runsc-<name>`. The session proxy, which parses traffic from those containers, now runs under the same runtime; before it ran under Docker's default.
- **AT-TRACE at a guessed commit** (`Job.Checks.treeRules`). A test log that names no delivered commit used to fail even when the bot had only guessed the delivered commit. In that case it is now unverified, as in the prototype.

## The sandbox planner rewrite

`Sandbox.Plan` and every planner in `Sandbox/Plan/` were rewritten. Planners now return a `LangPlan` of command lists, and `Sandbox.Plan` assembles the shell commands of a run in one place. Things to check:

- **Bugs the old code had**, each now fixed: phase 2 never `cd`'d into `/w/src`; the configuration files listed in `heldFiles` were restored in phase 2 but never moved aside in phase 1; the Daml plan never set `DPM_HOME` or the SDK's `PATH`, and never ran `dpm install` for another SDK; Gradle's fetch-only run would fail because no init script allowed an empty test filter; Gradle and sbt were never told about the proxy; Yarn and corepack shims were put on the `PATH` before they existed; a queued run took the first language's fetch even when its template was for another language; the comment showed a mangled command; the Python plan pip-installed every declared dependency at the top level; and a Rust toolchain pin's components and targets were read and then ignored.
- **TOML is now parsed with `toml-parser`** (`Dfreview.Toml`), and `multi-package.yaml` with `yaml`, instead of with hand-written readers. `toolchainPin` refuses any `[toolchain]` key other than channel, components, targets and profile, so `path` is still refused.
- **Proxy host groups** now come from the planner (`langSources`) instead of being guessed from substrings of the command. Check that each planner names every group it needs: sbt names `sbt` and `maven`; Yarn names `npm` and `yarn`; Daml names `github-api` when a package takes a DAR from a GitHub release.
- **The Daml SDK list** now comes from `sandbox/images.json` (`pinnedDamlSdks`) instead of being assumed.
- **A plan can now skip a run with a reason** (`plannedSkip`), for example Daml SDK 2. A run with no test command stops after phase 1 and passes if the download worked; its line in the comment says that nothing was built or tested, and why.

The commands are tested as text. Plans for every language have also run in containers on a test machine, and for every one but Haskell on Obsidian's test host.

## The host commands

`Host.Admin.*` replaces the shell scripts. `EgressSpec` runs `apply`, `remove`, `inputDropUp` and `inputDropDown` against stand-in `iptables` and `docker` scripts, which shows that the chains end up right. The commands of the setup steps, `check`, `reap` and `cleanup all` have run as root on a new machine, without LocalNet. The parts most worth a careful read are `Daemon.editDaemonJson` (it edits Docker's settings), `Disk` (it mounts and unmounts as root) and `Iptables.inputDrop` (its reading of the filter table is a security judgement).

## Threat model and container log limit

- `container.logMiB` in `config/limits.json` was read but never used. A run's phase log is now cut at that size while it is written (`Sandbox.Docker.runDockerCapped`); other host commands keep the 16 MiB cap.
- `docs/threat-model.md` was written against the Haskell code and keeps the prototype's numbering, T1 to T30. Where this version does less than the prototype, the attack path says so and `TODO.md` lists the gap.

## Phase A of the parity plan

Everything here was written in one sitting and has only unit tests of its pure parts, apart from what dry runs have since used: LocalNet in a session, the templates `cargo_run`, `daml_build`, `make_target` and `repo_script`, a run's variables from `localnet.env`, and AT-TRACE on a linked Actions run. Measurement runs have used the issue's title and body under a cutoff. The composition check has run once, in a rehearsal of the measurement on issue 554. `Sandbox.SessionSpec` also runs a session with its LocalNet on a stand-in for Docker. Read it with the same suspicion as the first-draft code.

- **LocalNet** (`Sandbox.Localnet.Attach`, `Sandbox.Localnet.Provision`, `Sandbox.Session`). A run on LocalNet used to join LocalNet's own network. It now joins a second internal network (`10.233.N.0/24`), to which only canton, splice and nginx are connected at fixed addresses. The session creates that network before `docker compose up` and removes it after `down`, because Docker will not remove a network that containers are on. Seen on a test machine with LocalNet 0.9.3: that `docker network connect --ip` takes an address outside the network's `--ip-range`; that `docker ps -q --filter label=com.docker.compose.service=…` finds exactly one container per service; that the format string reads Postgres's address; and that `forwarders.sh` starts under gVisor.
- **The probe decides** (`Attach.probeProblem`). No run uses a LocalNet unless the probe exits 0, prints at least one `ok` line and no `FAIL` line.
- **`localnet.env` is sourced by a shell** in the run's container. Its values are party ids and a synchronizer id that `parseProvision` takes only when they hold no character a shell reads, tokens made here, and fixed addresses and words, such as the id and the secret for the token endpoint. The Splice version in it comes from a pattern of digits and dots.
- **LocalNet's tokens** (`Provision.jwt`) are HS256 with the public secret `unsafe`. The test pins one token computed with Python's `hmac`.
- **Variables for a run on LocalNet** (`Templates.localnetExports`, `QueuedRun.queuedEnv`). `request_run` takes `env` pairs `NAME=LOCALNET_VARIABLE`. The command gets `export NAME="$LOCALNET_VARIABLE"` after `localnet.env` is read, and the comment shows it so. The value is always one of the names of `localnet.env`. The first pass is told which settings the delivered tests and examples read (`Agent.RunSettings.deliveredSettings`), since a test that finds none can end without its work and still pass. The answer to a run on LocalNet names the settings that the files in its arguments read and the run leaves unset (`unsetSettings`). The same run asked for again with other pairs takes the place of the first and does not count as another (`Agent.State.sameRun`).
- **A run on LocalNet with no version in the delivery** now uses the version MainNet runs (`Plan.planQueued`); before, such a run silently ran with no network.
- **Five more run templates** (`Sandbox.Templates`): `cargo_run`, `daml_build`, `sbt_task`, `make_target`, `repo_script`. A script's path may not leave the repository (`scriptPath`) and must be a file the review read (`Agent.Tools.Decide.absentScript`); a make target must have a rule in the root Makefile (`definesTarget`, a reading of Makefile lines that is deliberately simple). `make_target` and `repo_script` get the setup of the first own run of the repository's root, or none, and run after that project's build when it is a Node or a Daml project. They and `node_script` also have the Daml SDK, and a `daml` that hands its words on to `dpm` (`Sandbox.Plan.DamlShim`), when the repository holds a Daml package, unless one of its packages pins an SDK that the review does not run. The prototype's cited-line rule was not ported; its cheap form came back later (`docs/extraneous.md`, entry 16).
- **The model now sees the templates.** `describeTemplates` existed but nothing used it, so the model was never told which templates exist or what arguments they take. It is now part of `request_run`'s description.
- **`build.sbt` was not among the files read** (`Sandbox.Project.wantedFiles`), so no sbt project ever got a run.
- **A cargo flag that takes a value, given last without one,** used to be passed on without its value; it is now refused.
- **The measurement's composition** (`Eval.Composition`, `Eval.Commands.runScore`). The summary gained `composition`. `teamIssues` is every number the ledger's `team` and `teamAffiliated` categories exclude. A milestone counts as having a LocalNet run when `sandbox.json` holds a run on LocalNet that started and did not end unverified, and `assess.json` does not say the result was refused.
- **The issue under a cutoff** (`AsOf.issueAsOf`). The title is the one the first rename after the cutoff replaced. The body is read at its last revision by the cutoff, and left empty with a note when that cannot be read or when GitHub lists more than 100 revisions. The run fails when the edit history itself cannot be read. The start job finds the milestone by the title the issue had then.
- **AT-TRACE and CI runs** (`Checks.Attestations`). Each linked Actions run gives a check of its own: pass when GitHub records a delivered commit and the conclusion `success`. A run at another commit fails, unless the report names that version, the delivered commit of its repository is not known, or the report links another run of that repository that passed. The first ten linked runs of a comment are read.
- **`Sandbox.Session` was split**: the session's opening and closing stay, and one run's two phases moved to `Sandbox.Session.Run`.

## The proposal reader, compared with the prototype's

The reader of a proposal's criteria (`Dfreview.Spec.*`) was rewritten in this round. It now follows the prototype's rules one for one, and reads the structure of the Markdown from `cmark-gfm`'s tree, where the prototype finds it with patterns on raw lines.

### How the two were compared

The prototype's reader was run on three sets of texts, and its output is the expected result of the test `Spec.RealProposalsSpec`. `test/fixtures/proposals/README.md` says how the files are made.

| Texts | Cases | Agree | Differ, with a listed reason |
|---|---|---|---|
| Seven proposals among the prototype's fixtures, and two issue bodies | 36 | 35 | 1 |
| Every proposal text that the prototype's own tests give its reader | 392 milestones | 392 | 0 |
| Every issue body that those tests give it | 123 | 108 | 15 |

A case agrees when the two readers give the same criteria: the same ids, kinds, line numbers and words, and the same counts of criteria that are not judged and of sentences about how the Fund decides. Marks of emphasis and inline code are left out of the comparison.

Before the rewrite, 160 of the 515 recorded cases differed. Adding rules one at a time to the first reader did not close the gap, because the prototype's reader is a state machine over lines, and its rules depend on one another.

### What changed, and where to look

- **`Spec.Walk`** is the core: one pass over the lines of a section that keeps what is open. Its module comment states the rules. `Spec.Bare` does the same for a section with no labelled list.
- **`Spec.Page.classify`** decides what each line is. A line is a list item, a heading or a table row only where `cmark-gfm` says so. A rule is one of its thematic breaks, or a line that starts with a pipe and is in no table.
- **`Spec.Find`** ties an issue to a section by number and title. When two headings have the same milestone number, the first is now taken, unless the issue's title says which one is meant. Before, neither was taken. This follows the prototype.
- **`Spec.Scope`** decides from a criterion's wording for whom it is set. It and `Spec.Labels` hold the patterns that the planned model calls would replace.
- **A criterion longer than 8,000 characters leaves its milestone with no criteria**, and the comment says so (`Spec.Draft.maxCriterion`). The reasoning: judging the first 8,000 characters of a promise could pass the milestone on part of what was promised.
- **An issue body is read whole.** The first reader read only the body's section for the issue's milestone.
- **The dependency gate now reads more of the proposal** (`Gates.Facts.sectionTextOf`, `Proposal.proposalParts`). The milestone's text is its section together with the lines of the proposal-wide acceptance section that it is judged by. So a pull request that is named only in such a line now counts as a dependency.

### The sixteen cases that still differ

`test/fixtures/proposals/differences.json` lists them in seven groups. In four groups the bot follows what GitHub shows, and I think it is right. In two it reads what the prototype passes over. The last is a shortcoming of the bot.

- **Raw HTML (8 cases).** The bot reads the words that GitHub shows for raw HTML, and never the tags. The prototype keeps the tags as words of the criterion, so `<p>Release notes</p>` is a criterion that starts with `<p>`.
- **An image (1 case).** The bot leaves an image out of a criterion. The prototype keeps the image's alternative text.
- **A link whose address holds brackets (1 case).** The prototype ends the address at the first closing bracket.
- **A table row broken over two lines (1 case).** GitHub shows the second line as a row, and the bot reads it as one.
- **A deliverable of one short word (3 cases).** The bot takes "SDK" in a table for a deliverable. The prototype drops every item of fewer than eight characters.
- **A list under another title (1 case).** Milestone 4 of BitSafe's proposal lists its work under "Maintenance covers:", and none of its labels names deliverables. The bot reads that list as the deliverables. The prototype gives the acceptance criterion alone.
- **A link written with a reference, `[text][name]` (1 case, a shortcoming).** The bot reads each paragraph of criteria on its own, without the link definitions of the rest of the page. The brackets therefore stay in the criterion's words. Nothing is lost, but the text reads badly.

### Not carried over, or not compared

- **A line that starts with "•" is no list item.** The prototype reads it as one. GitHub does not, and no fixture has such a line.
- **The notes are plainer.** The prototype's note on a line whose sentences are set for different milestones says "in part of line 13". The bot's notes name whole lines.
- **What a reader does not see** is taken out by `Markdown.visible` (HTML comments and invisible characters) before the page is read. The prototype's own function for this does more: it also decodes character references that hide characters, and rewrites reference-style links. The two have not been compared case by case.
- **The loader** (`Spec.loadSpec`) was not compared. It says why no section was tied, including the case of a guess, but the prototype's loader has more notes, for example on a title that names several milestones. When none is tied, the criteria come from the issue, and the merged proposal still says who the grantee, the champion and the organization are.

### Speed, and two findings about libraries

The first reader took minutes on some texts of the size that GitHub allows for an issue body. The causes were in this code: lines were looked up in a list, the text was parsed again for every paragraph, and a sentence was searched from its start for every character. The reader now parses the text once (`Spec.Page`) and reads it in a time that grows with its length. Two tests in `Spec.CriteriaSpec` and one in `Spec.SectionsSpec` hold it to that with a time limit.

Two costs remain that come from libraries. Both were measured in this round, and neither is fixed.

- **`cmark-gfm`'s Haskell binding takes about 27 µs for each node** when it copies the parsed tree out of C. The C parser needs 1 ms for a text on which the copy needs 108 ms. The likely cause: the binding makes a safe foreign call for every field of every node, from inside a recursion that is as deep as a block has siblings, and each safe call makes GHC's runtime walk the stack. A body of 32,000 lines therefore still takes about 2 s to read. This should be reported to the binding's maintainers.
- **The `pcre2` package finds all matches of a pattern in a time that grows with the square of their number.** 4,000 matches took 0.1 s and 16,000 took 1.3 s. The sentence splitter had used a pattern for this, and now makes one pass by hand (`Spec.Sentences.starts`). Other callers of `Regex.allMatches` and `Regex.allCaptures` on long texts have the same cost; they were not looked at.

### Two readings that both readers share and that look wrong

- In the Nodejumper proposal, Milestone 4 holds a table of payment tranches. Both readers take its rows for milestone sections, and number them 150, 160 and 910 after the amounts in the table's payout column.
- Both read a lead-in such as "Demonstrated on DevNet:" as a criterion of its own. Of one read from a proposal, the comment now says which criteria it is the condition over (`Post.Render.Criteria`).

## Other changes of the same round

- **Few Haskell source files name the prototype any more.** The comments that did were reworded. The files that name it now do so for the format of its marks export (`Marks.Issue`, its test and the help of `dfreview marks --jsonl`) and for a field of its claims (`Types.FindingsSpec`). Where a folder of fixtures has a README, it says where the fixtures come from.
- **The names of a pattern's groups come from PCRE** (`Dfreview.Regex.compileRegex`). They used to be found by a hand-written scanner of the pattern's text. `compileRegex` now asks the `pcre2` package for them, and the package also reports why a pattern does not compile. As a result, `namedCaptures` works only for a pattern that was read by `compileRegex`. Every pattern of the gate list is read that way.

## The test host's token check uses a library

`Host.Oidc` used to check GitHub's OIDC token with code of its own: it split the token, read the header and the keys, verified the RS256 signature with `crypton`, and compared the times. The `jose` package now does all of that (`verifyJWTAt`), and `Host.Oidc` keeps only what is the host's own. The reason for the change is that this check guards the test host, and a JWT verifier written for one program is a place where mistakes are easy to make and hard to see.

**The change found such a mistake.** The old code counted a token's `exp` and `nbf` in seconds from 17 November 1858 (day 0 of the Modified Julian calendar, which is what `toEnum 0` gives for a day) and not from 1 January 1970. Against the host's real clock, every real token would have looked about 111 years expired, so the host would have refused every plan. The test did not see it, because the test's clock was built from the same wrong start. The first run of the old tests against `jose` failed on exactly this: the library accepted the token that the test called expired. The test's clock now counts from 1970.

What changed, and what did not:

- **The same tokens are accepted and refused**, as far as the tests can say. Apart from the clock, every test from before passes without a change to its tokens. The test still signs its tokens itself, with `crypton` and not with `jose`, so that the library is checked against something other than itself.
- **The host still requires an issuer, an audience and an expiry.** `jose` checks each of these only when the token has it, and accepts a token that has none. `verifyToken` therefore asks for the three after the library has passed the token, and refuses an audience that names anything besides this plan. A new test covers each case.
- **Only RS256 is accepted**, by setting the library's list of algorithms to that one. A new test covers a token that names HS256.
- **GitHub's own claims are a typed record** (`GitHubClaims`: repository, ref, environment, run, and so on). A token without one of them does not parse, and the refusal says which. The values are compared with the host's as before.
- **The words of some refusals changed**, because the library reports fewer distinct causes than the old code did. For example, a header that is not UTF-8 and a header that is not JSON each had a sentence, and now share one.
- **The keys are `jose`'s `JWKSet`**, read from GitHub's JSON by the library, and now in a module of their own (`Host.Oidc.Keys`) with the hourly cache. The old code refused a key set that held anything other than RSA signing keys. The library reads any key type it knows, and a key of another type cannot verify an RS256 token.
- **The key is no longer chosen by the header's `kid`.** The old code took the one key of the set that the token named, and refused a token that named none. The library tries every key of the set that can check an RS256 signature. A token is accepted only if one of GitHub's keys signed it, as before.
- **`lens` is a new dependency**, which `jose` brings in anyway. `Host.Oidc` uses five of its functions (`view`, `set`, `preview`, `review`, `lens`) because `jose` offers its settings and claims only that way. No other module uses it.

LocalNet's development tokens (`Sandbox.Localnet.Provision.jwt`) are still put together in that module. They are signed with the public secret `unsafe` and protect nothing. Signing them with `jose` would need a source of randomness that HS256 does not use, and would make a pure function fallible. The JSON of the token is now written by `aeson`, where it was written as text before, so a user name with a quotation mark could no longer break it.

## The model loop, compared with the prototype's before the first real call

Before this bot's first request to the model's API, the loop (`Agent.Loop`) was read side by side with the prototype's (`src/agent/loop.ts`), which has run on twelve milestones, and with the request and answer types of Anthropic's SDK at the version the prototype uses (0.134.0). The loop was then rewritten. It is now four modules: `Agent.Model` (the model and the HTTP call), `Agent.Wire` (the JSON of a request and an answer, pure), `Agent.Pass` (the types of a pass and its tools) and `Agent.Loop` (the loop itself).

What the old loop did differently from the prototype, and what it does now:

- **An answer's content was rebuilt before it went back.** The loop kept the text and the tool calls of an answer and dropped every other block. The API requires the thinking blocks of an answer that calls tools to come back unchanged, so the first request with thinking would have been refused. The content now goes back exactly as it came.
- **The model was not asked to think.** The request now sets adaptive thinking and an effort for each pass (`medium` for the evidence pass, `high` for the others), as the prototype's does.
- **Only the instructions were cached.** Every turn paid the full input price for the whole conversation so far. The request now also carries the API's cache mark for the request as a whole, so each turn reads the conversation up to the turn before from the cache, at a twentieth of the price.
- **The cost ceiling of a turn was worked out from the bytes of the whole request.** Bytes are an upper bound on tokens, but for English text and JSON the bound is about four times too high, so a long pass would have stopped at "cost limit" with most of its budget unspent. The ceiling is now the tokens that the API counted for the last request and its answer, plus the bytes of what was added since.
- **Nothing checked the context window.** A request that could pass the model's window with a full answer is now not sent, and the pass stops with "context limit". The window is `contextWindow` in `config/limits.json`.
- **An answer cut off at the output limit had its last tool call run** with whatever part of its input had arrived. That call now gets the answer "This call was cut off at the output limit; send it again."
- **A paused turn was taken for an answer without tool calls**, and the model was told to continue. The API continues a paused turn when the same conversation is sent again, and that is now what happens.
- **At the tool-call cap the pass ended with that answer**, so the model never read that the cap was reached, and every criterion without a verdict became "Can't verify". Now each further read is answered with a note that says what to decide, decisions still run, and the pass goes on until the model finishes or another limit stops it. The pass's result records that the cap was reached, and the evidence check does not count a map made after that as finished.
- **A finish counted even when a decision in the same answer had been refused.** The pass ended, and the model never read the refusal. Such a finish is now taken back and answered with a sentence that says so.
- **A failed connection ended the pass.** It is now tried again like an answer of 429 or 5xx (eight more times over about four minutes, or after what the API's `retry-after` header asks for, up to a minute). A request that timed out after ten minutes is not sent again.
- **A turn that another model served was charged at the asked model's price.** The pass now stops, since that model has no price. A dated name of the asked model counts as the asked model.
- **No record of a pass was kept.** Each pass now appends its conversation to a file in the run folder (`evidence.transcript.jsonl`, `investigate.transcript.jsonl`, `assess.transcript.jsonl`): the first message, each answer, each tool result whole (with `cut` true when the model got only its first 200,000 characters), and how the pass ended. The workflow uploads these as artifacts of their own, for people. No job goes by what they say, and the manifest only records their sha256.
- **The model was not told what it had left.** Every tool result now ends with a line such as "[turns left 9 · tool calls left 8 · input tokens left 999990]", as in the prototype, so that the model can pace itself.

Known differences that remain:

- **The request is not streamed.** The prototype streams its answers. This loop waits for the whole answer, with a timeout of ten minutes. An answer of full length (32,000 tokens) can take longer than that, and some networks drop a connection that is silent for minutes. Watch for timeouts in real runs.
- **The model key is still a stored secret** (`ANTHROPIC_API_KEY`). The prototype exchanges GitHub's identity token for a credential through Anthropic's SDK.

## Checked before the first runs with real keys

- **Every GraphQL query and the one mutation are valid against GitHub's published schema.** The seven texts (`AsOf`, `Board.GitHub`, `Gates.Board`, `Gates.Facts`) were taken from the compiled modules and checked with the `graphql` reference library against `schema.docs.graphql`. All seven passed unchanged. Those of the gates and of `Board.GitHub` have since been sent for a test repository with a board of its own, and GitHub answered them. The answers to the queries are fixtures of the specs (`test/fixtures/board/`, `test/fixtures/open-pulls.json`). GitHub has also answered the two of `AsOf`, in dry runs with a cutoff. For the Fund's own board, what the schema does not say (permissions, limits, what a field holds) is still unknown, but for one thing: a token without Projects access gets no item of an issue on that public board, and no error. The query in `Gates.Board` is gone: the gates now decide from what `Board.GitHub` reads, whose query asks for the column of each change as well.
- **`actionlint` reads the three workflow files without an error**, YAML anchors included. Its one finding was an anchor that nothing used, which is gone. Every command line in the workflows names a subcommand and options that the programs have, and no `${{ }}` expression stands inside a `run:` script.
- **Checked since:** `Job.Route` has read GitHub's own event payloads in a test repository.

## Look-alike letters in the bot's sentences (T13)

The wording check matched its banned words against the sentence as written, so "аpproved" with a Cyrillic "а", full-width letters, or a zero-width space inside a word got past it. The prototype had a table of about 130 look-alike letters for this.

The check now reads the sentence as a reader sees it (`Dfreview.Text.Letters.readAs`): Unicode's compatibility decomposition from the `unicode-transforms` library turns full-width, mathematical and ligature letters into plain ones, and accents and invisible characters are dropped. A sentence that then still holds a letter or digit outside ASCII is refused, with a sentence that tells the model to write plain English letters and to put a name that needs other letters between backquotes. This covers every letter of every other alphabet, so no table is needed. The cost is that a name such as "Łukasz" must stand between backquotes.

`People.Org` compared organisation names with a table of its own, 180 lines of accented Latin letters. It now uses `readAs` too, and keeps a table of the nine letters that Unicode does not decompose (ø, ł, ß and the like). One defect went with the old code: a name whose accents were written as separate combining marks was cut in two at each mark.

## A delivered repository's archive is unpacked by a library, within limits (T18)

`Workspace` unpacked an archive with the `tar` program, and nothing limited what it unpacked to. `Workspace.Archive` now reads the archive with the `tar` and `zlib` libraries:

- Only regular files and folders are written. Links, devices and pipes are left out. (The `tar` program wrote links, and the reader skipped them afterwards.)
- A file or folder whose path is absolute or holds `..` refuses the whole archive. The `tar` library makes that check.
- The files' sizes are added up before each file is written, and the entries are counted. An archive that unpacks to more than 2 GB, or holds more than 200,000 entries, is refused. The prototype had the first limit and not the second.
- Damaged gzip, bytes that are not tar, and an archive that names a file and then a file below it are each refused with a sentence that says so.

The `dfreview` program no longer runs `tar`. The test host's `localnet pull` still does, for LocalNet's own release.

## A daily limit on reviews of all issues (T2)

The three runs a day were counted for each milestone issue, and nothing limited the reviews of all issues together. The prototype had such a limit (`DFREVIEW_MAX_RUNS_PER_DAY`).

The start of a review now reads GitHub's list of the review workflow's dispatched runs of the day (`Trigger.History`) and counts those dispatched before its own. At thirty (`reviewsPerDay` in `config/limits.json`) the review does not go on, and the bot comment's status line says so. Nothing is held back: the daily pass finds the report again, and a `/verify` has to be repeated, which the status line says. When the list cannot be read, the limit is taken as reached. A measurement and a run outside GitHub Actions are not held to it. The start job needs `actions: read` for this, which the workflow template now gives it.

This is simpler than the prototype's count in two ways, both on purpose. The prototype counted only runs that went on past their start, which took one more read for each run of the day. Here every dispatched run counts, since the router dispatches only what its rules admit. And the prototype kept a run that was over the limit and dispatched it again later; here the daily pass does that, as it does for every report the bot missed.

From the same list the start rebuilds an issue's own run count when the bot comment's state cannot be used (T4). The prototype's run names gave the starter as well; here every run of the issue counts, unless the daily pass started it.

## The test host: its queue survives a restart, and it takes only plans of its own commit (T30)

- **The queue of plans is kept in a file** (`plans/queue.json` in the host's data folder, `Host.Queue.Store`), written whole after every change. It used to be in memory only, so a restart forgot the waiting plans and started the limit of six plans per issue per day from zero. After a restart, a plan that was waiting still waits if the host is at the commit of the bot that made it, and has failed otherwise; a plan that was running has failed with a sentence that says why: its session may be half done, so it is not run again. A queue file that cannot be read stops the service, since an empty queue in its place would reset the day's limits. Finished plans are forgotten after thirty days, and their folders removed, when the service starts and once a day.
- **The host takes only a plan of the commit it was built from.** A plan carries no commands; the host works them out with its own code. If the host and the bot that made the plan were at different commits, the host could run other commands than the review expects. The plan's `start.json` names the bot's commit, and the plan's token covers that file. The host answers 409 to a plan of another commit, and to every plan when it does not know its own.
- **Each program now knows its commit.** The start job read the bot's commit from `DFREVIEW_TOOL_COMMIT`, which nothing set, so `start.json` and the review's header named no commit. The Nix build now sets it, in a wrapper around the programs, from the commit the flake is built at. A build of a tree with uncommitted changes names none.
- The prototype's host ran from a git checkout, and checked that the checkout was clean and at the commit the Fund's workflow file pins. This host is a Nix build, which cannot be edited in place, so the check that is left to make is the one above. It does not read the Fund's workflow file.
- `Host.Server` was split: the routes are now `Host.Routes`.

## A session's total CPU time and downloads are limited (T25)

`cpuMinutes` and `downloadGiB` in `config/limits.json` hold for a whole session. The session reads both before each phase (`Sandbox.Session.Usage`). Once one is used up, nothing more starts, and each run that is left says which limit it was. A run that has finished keeps its result. When one of the two cannot be read, the session goes on without that limit.

- **CPU time** is what the `cpu.stat` of `dfreview.slice` has grown by since the session's proxy started. Every container of a session is in that slice, and the host runs one review at a time, so this one number holds the CPU time of the runs, the proxy and LocalNet, also of containers that are already removed, and that of a LocalNet that a person has open meanwhile (`dfreview-host localnet open`). The limit is 240 minutes: what one container at its 4 CPUs uses in the session's 60 minutes. The runs go one at a time, so in practice only a session with LocalNet can reach it.
- **Downloads** are the sizes in the proxy's access log, added up. The whole log is read each time, since Squid writes a tunnel's line only when the tunnel closes, which can be after its fetch has ended. The limit is 15 GiB. With the prototype, a Daml SDK that the image does not have was a download of 1.03 GB. A review can have twelve runs, and if each downloads such an SDK, they stay within the limit. Six of them would have reached the prototype's limit of 5 GiB.
- The prototype also stopped a container that was running when a limit was reached. Here the check is between phases, so one phase can take a session past a limit, by what it uses in its 15 minutes.

## Test counts, compared with the prototype's (Phase E)

`Sandbox.Output.Counts.testCounts` reads how many tests passed, failed and were skipped from the log of a test run. Every log that the prototype's tests give to its own function of that name was recorded, with the counts the prototype reads. The 330 logs of at most 20,000 characters are the cases (`test/fixtures/output/`, whose README says how they are made).

The bot's reader agreed on 173 of the 330. It read nothing from vitest, node:test, mocha or sbt, which together are most of what a TypeScript or Scala delivery prints. It did not take off the prefix that pnpm, Yarn or turbo puts before each line of a workspace's output. It counted some lines of Gradle, cargo and jest twice, and read Go's line for each package as a test.

The reader was replaced by a port of the prototype's rules, and now agrees on all 330 (`Dfreview.Sandbox.Output.CountsSpec`). It is a fold over the log's lines, with one small state and one function for each runner, in `Sandbox.Output.Counts` and five modules under it. Each module's header lists the lines it reads, with an example of each.

Three things a reviewer should know:

- **The counts are what the log says.** A project writes its own log and can print any summary line. A count never makes a run pass; the run's exit status decides that. A count of failed tests does fail a run, after a time limit, a missing tool and a full disk or `/tmp` but before a memory kill that Docker reports, unless each failed test's report shows what the test environment lacks and the build step before the tests, where there is one, did not stop on a compiler's error (`Sandbox.Output.classify`). A Go package that failed with no failed test counts as one failed test, but not in the record of a run where it stopped for want of what the test environment lacks (`recordedCounts`): the run's reason then says how many packages stopped, and which.
- **One rule reads a line this bot's plans never print.** The prototype's Gradle plan reports whether a test task retries failed tests, and its counter then counts each test by its last run. The rule is ported, but this bot's Gradle plan prints no such line, so a retried test still counts once for each run.
- **`Sandbox.Output.classify` and its helpers** (which line of a failed log to quote, what a run needed that the environment lacks) have not been compared.

## The routing reads real event payloads

`Job.Route` had never read a payload shaped like GitHub's. The reading of a payload is now a module of its own (`Trigger.Payload`), tested on the ten payloads of the prototype's fixtures (`test/fixtures/events/`): comments that are a report, a `/verify`, a `/wrong` and a vote bot's message, an edited comment, an edited issue body, a label, and the schedule. All ten are read as the payload says.

One thing changed. A comment on a pull request reaches the bot as a comment on an issue that carries a `pull_request` member. Only the workflow's `if:` left such comments out; the code would have taken a `/verify` there for a start request. `Trigger.Payload.eventOf` now reads nothing from such a comment.

One thing was found and left: the event type has a `ManualDispatch` case that nothing ever builds. A manual dispatch of the review workflow reaches the start job through its options, not through a payload. The case is still used by the tests of the rule for manual runs.

## The writer is a package of its own (T9, T28)

The three jobs that hold the GitHub App's token built the whole bot before they minted it, so every module and every package of the bot ran, at least as build input, where the token was about to be. The prototype's writer needed no package at all.

The writer and the modules it imports are now a package of their own, `writer/`, with its own cabal file and its own output of the flake (`nix build .#writer`), and the writing jobs of both workflow templates build only that. The rest of the bot depends on the package for the modules the two share.

- **What is in it:** 21 modules, about 3,500 lines: the writer itself (`Write.*`), the board (`Board`, `Board.GitHub`), the GitHub client, the bot's state and status line in its comment, the reading and writing of a run folder's files by digest, the readers of `/wrong` and `/verify`, and the types of what the writer reads.
- **What it depends on:** 15 packages (`aeson`, `aeson-pretty`, `crypton`, `http-client`, `http-client-tls`, `http-types`, `pcre2`, `optparse-applicative`, `text`, `bytestring`, `containers`, `vector`, `time`, `directory`, `filepath`). It needs none of `cmark-gfm`, `jose`, `yaml`, `toml-parser`, `tar`, `zlib`, `tagsoup`, `warp` or the Unicode tables.
- **Two moves made it this small.** The writer imported `Types.Artifacts`, which names the type of every file of a run folder and so imported the types of claims, verdicts, evidence and sandbox runs. The six types the writer reads are now `Types.Writes`. And the writer imported `Marks` to know a `/wrong` command when it sees one; that parser is now `Marks.Command`.
- **What to keep in mind when changing it:** a module under `writer/` must not import a package that `writer/dev-fund-reviewer-writer.cabal` does not list. The build fails if it does, which is the point.
- The tests of the writer's modules are still in the bot's one test suite.

## Modules brought under 250 lines

Eight modules were split by moving declarations, with no change to any of them: `Config` (into `Config.Limits`, `Config.Prices`, `Config.Rules`), `Eval.Score` (`Eval.Outcome`, `Eval.Score.M1`), `Eval.Draw` (`Eval.Draw.Plan`, `Eval.Draw.Pool`), `Agent.Tools.Read` and `Agent.Tools.Decide` (`Agent.Tools.Common`, `Agent.Tools.Answers`, `Agent.Tools.Verdicts`), `Board.GitHub` (`Board.GitHub.Answers`), `Evidence.Checklist` (`Evidence.Checklist.Words`) and `Evidence.Signals.Kinds` (`Evidence.Signals.Assurances`). `Agent.Loop` and `People.Org` came under the limit through the changes described above. Some of these modules have grown over it again.

## Reviews of twelve past milestones, compared with the prototype's

Both bots reviewed the twelve milestones that `eval/exclusions.json` lists under `backtest`, in dry runs with the model off and no test environment. A script paired their checks by rule and subject, and their gates, delivered commits and missing evidence items by name. A check whose subject they word differently counts once on each side. Of the 216 differences, 169 are in checks, 13 in gates and 27 in missing evidence items, and 7 are milestones whose delivered commits differ.

| What the bot does | Causes | Differences |
|---|---|---|
| Follows a written choice | 13 | 109 |
| Repairs a fault of the prototype | 8 | 58 |
| Says the same in other words | 3 | 49 |
| In all | 24 | 216 |

The number after a cause is its count.

### Where the bot follows a written choice

- **The vote gate (11).** The prototype leaves it unknown, as it also asks whether the vote opened before the champion's endorsement, and no champion is known. The bot keeps to question 3 of `docs/committee-questions-m1.md`. The prototype also tells of an issue closed before its vote ended and of earlier rounds with no binding vote. The bot leaves both out, as a review normally runs before the vote ends.
- **A vote opened before an edit of the report (1).** The bot dates the report by its last change (`Gates.Vote.Types`) and flags the vote. The prototype dates it by its posting.
- **A pull request that the report calls closed (1).** The prototype flags it as not merged. The bot passes it by question 2, as only the report names it.
- **A report from outside the grantee set (40).** The bot does not read it until a listed reviewer or the milestone's champion links its author (question 13). A review started by hand names the account and says how to link it. The prototype reads it when the grantee set posted none, as on two milestones.
- **Builds and tests (17).** The prototype lists each planned build or test as not run, and names the repositories it could plan none for. The bot says in one notice that the review built and tested nothing (`Post.Render.Notices`), as `docs/deploy.md` asks.
- **The branch head at the report's last change (6).** Where no version is fixed, the bot takes the branch as it was then (`Job.RequirementsCollection.reportTimeOf`), and the prototype as it was when the report's first comment was posted.
- **A release behind its branch (5).** The bot takes the cited release (`Checks.Delivered.deliveredTarget`). It leaves unverified a file and a README section that only the branch has (`Checks.Links`). The prototype reads the branch that the links name.
- **MS-REF with no version fixed (4).** The prototype fails it as Minor. The bot leaves it unverified (`Checks.Delivered.guessedTarget`), which `Types.Check` calls no finding.
- **Checks left out as extraneous (19).** `docs/extraneous.md` drops MS-DEADLINE, REF-QUOTE and the part of REF-HIDDEN that reads GitHub's page. Its README check (entry 9) needs no list of settings that only the code names. The prototype never posts MS-DEADLINE or that list.
- **Linked CI runs (2).** The bot judges them by the commit and result that GitHub records, as REQ-4 of `docs/requirements-m1.md` asks. It passes the one at the delivered commit and leaves the one at another commit to a person. The prototype could not read their logs.
- **A confirmation with no account named (1).** The report names no account to compare (REQ-3). The prototype lists the comment as unverified. The bot shows it among the other links, with its author and day.
- **A network that is only named (1).** The bot asks for proof of a run where a criterion asks for steps on a network (`Evidence.Signals.Conditions`), and the prototype wherever one names a network.
- **Settings read only with a prefix (1).** The prototype leaves two README settings unverified, as two files write them without the prefix. The bot passes over such files (entry 9 of `docs/extraneous.md`) and puts both in a finding.

### Where the bot repairs a fault of the prototype

- **Repositories at cited releases (12).** On one milestone the prototype finds no delivered repository, though the report links releases of two that the proposal names. The bot takes both at those releases (`Checks.Repos.deliveredRepos`).
- **Folders, patterns and bare file names (11).** The prototype passes over a folder with no slash at its end, a pattern, and some bare names such as `install.sh`. The bot looks them up (`Checks.Paths`). It also lists the paths of a report that links no repository, and asks the linked sites for a document that no tree holds (`Checks.Files`).
- **A third party's repository (9).** On one milestone the prototype takes as the delivery a third party's repository that uses the team's API. The bot names it as linked and not checked as delivered code, so only the prototype confirms the two files that the report names there.
- **The checklist's words (7).** Both bots share the checklist. Only the bot keeps to its words on branch links, party IDs, hosted docs, published packages and proof that steps on a node ran.
- **Usage counts (6).** Only the bot lists a count that stands after its label or counts projects (`Checks.Usage`).
- **A version stated for a list (4).** Only the bot reads one version given for three packages (`Checks.Versions.listedPackages`). It takes the commit of that version's tag as the delivered one (`Checks.Delivered.publishedVersions`).
- **Settings that only the bot finds (4).** The prototype checks a README setting alone in a code span only where its line speaks of the environment or of setting it. The bot needs no such words where the code uses the name as a setting (`Checks.Names.usesAsSetting`). Any other name counts only where such words stand beside it or over its list (`Checks.Names.toldToSet`, `listNames`), since a README names constants and error codes in the same way. It also reads the names that a test hands to a function of its file (`Checks.TestReads`).
- **Attached files and commits with no CI run (5).** Neither bot opens the pictures and videos attached to a report. Only the bot counts them and gives their lines (`Checks.Links`). Only the bot says that two delivered commits have no check run (`Checks.Ci`).

### Where the two say the same in other words

- **A closing slash (22).** The prototype drops the slash that ends a linked address, and the bot keeps it.
- **Subjects of MS-NAMES (14).** The same names have the same results under other subjects. Two findings are Major, as in `criteria/dev-fund.json`, and Minor in the prototype.
- **Items that do not block (13).** Both bots list them. The script read only the prototype's blocking items, so it missed eight that only the prototype lists.
