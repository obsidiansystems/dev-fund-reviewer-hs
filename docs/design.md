# Design

This project is a Haskell rewrite of FTP's TypeScript prototype of the Milestone Review Bot. The prototype had about 92,000 lines of source code and 222,000 lines of tests. The rewrite keeps the behaviour that the approved grant proposal asks for and drops the rest. A copy of the proposal is in `test/fixtures/proposal-table-style.md`. `docs/comparison.md` compares the two versions feature by feature.

This document covers:

1. what the bot does,
2. what was dropped from the prototype, and why,
3. the coding conventions,
4. the module layout,
5. the design decisions that differ from the prototype,
6. the security properties the design is meant to guarantee, and
7. the agent framework, the tolerance of the evaluation, and the limits of one review and of one month.

## 1. What the bot does

A review is a sequence of jobs. All the jobs of one review share a folder, called the *run folder*. Each job reads the JSON files that earlier jobs wrote there and writes files of its own. Before reading a file, a job checks the file's SHA-256 digest against the digest that the writing job published.

| Job | Output | What it does |
|---|---|---|
| route | (none) | Looks at an event in the Fund's repository and decides whether it starts a review, and whether a delivery report in it gets a status line saying that its author is not linked to the grant. |
| start | `start.json` | Works out who started the run, whether the run limit allows it, who the grantees and the champion are, and when the review must finish. |
| write start | `board.json` | The writer posts a status line saying that a review has started. It also reads the project board for the gates, since their job has no token that can. |
| checks | `checks.json` | Runs the committee's gates and then the code checks. No model is involved. |
| evidence | `evidence.json` | Decides whether the delivery report contains enough evidence to review. It uses one short model pass plus code. If evidence is missing, the review stops here. |
| investigate | `investigate.json`, `queued.json` | The model gives each criterion a draft verdict, and is told where the evidence check found something for it. Every fact it relies on must be cited as a location. The model can also ask for other steps of the delivery to be run, and is told which settings the delivered tests and examples read from the environment, so that it can give a run on LocalNet those that LocalNet has a value for. |
| sandbox | `sandbox.json` | The test host builds and tests the delivered code and returns a signed result. |
| assess | `assess.json` | One model pass reads the results of the builds and tests. A second pass tries to disprove each verdict, and confirms it or puts its own in its place. A verdict that it did neither for is shown as Can't verify. |
| verify | `final.json`, `final.md`, `verdicts.json`, and `full.md` when the comment is cut | Opens every cited location again, writes the comment, and applies the posting policy. If delivered code that a verdict cites cannot be downloaded again, the job fails, unless GitHub no longer shows the repository. No model is involved. |
| write publish | (GitHub comments, board Status) | The writer posts the comment and sets the Status on the project board. If verify did not finish, or GitHub refuses the comment, it says on the issue that the run could not finish, but not over a review posted since the run started. If it cannot set the Status, the job fails after everything else is written. |
| manifest | `manifest.json` | Records what happened in the run. |

The bot is split into three programs because each one is trusted with something different:

- **`dfreview`** runs every job above except the two that write to GitHub and, in a review on GitHub, the sandbox job, which runs on the test host. It never holds a write credential.
- **`dfreview-write`** is the writer. It is the only program that runs with the GitHub App's token. It calls no model. It posts the contents of `start.json` and `final.json` after checking them again, and it reads the project board for the gates. For a delivery report by an account not linked to the grant, it writes the status line itself, from the issue and the account that the events workflow takes from its event, and whether a `/verify` by a listed reviewer or the milestone's champion would link the account.
- **`dfreview-host`** is the service that runs on the test host. It holds the key that signs test results and no GitHub credential. The same program sets up and checks the host it runs on. The service runs as root, and so must every command but `check`, `keygen` and `reap --dry-run`.

### Terms

- **Champion**: the committee member who sponsors a grant and reviews its milestones first.
- **Grantee set**: the GitHub accounts that count as the team delivering the milestone.
- **Listed reviewer**: a person named in the Fund's `reviewers.yml`. Listed reviewers can start and rerun reviews.
- **Claim**: a location that the model cites as the source of a fact, such as a range of lines in a file, a package version on a registry, or a line of a test log.
- **Heads-up**: what the bot reports instead of a verdict when a criterion needs a human quality judgement, for example "the documentation is clear" or "the guide is comprehensive".
- **Gate**: a check of the committee's process, such as whether the champion has endorsed the delivery. Gates report a result but never stop a review.

## 2. What was dropped, and why

| Dropped from the prototype | Reason |
|---|---|
| The hand-written Markdown parser (8,000 lines), the HTML tokenizer and the Unicode tables | The rewrite uses `cmark-gfm`, which is GitHub's own Markdown parser. |
| The machinery that compared every text against GitHub's rendered HTML page (`held.ts`, `page.ts`, the page recorder and watcher, the emoji table) | This existed to double-check the hand-written parser. With GitHub's own parser, it is no longer needed. |
| The "gates-only refresh" mode, deferred runs, and the merging of cancelled runs | The proposal does not ask for these. The daily pass now simply reviews a report that has changed and skips one that has not. A run that takes the place of one that waited for a listed reviewer's `/verify` does what that asks. |
| The division of a verdict into "parts", "gaps" and "overlaps", and the mark on a claim that rests on code from before the grant | The proposal asks for one verdict and a one-line reason for each criterion. What changed since the grant is a list that the model can ask for (section 5). |
| The grammar that detected "decision words", the tables of look-alike characters, and the per-language comment lexers | A simpler check enforces the same rule: one plain sentence, with no links and no words that judge quality or recommend a decision. |
| The rules MS-DEADLINE, REF-QUOTE and RULES-STALE, the coverage report, and the local Markdown report | These were heuristics used only in local runs, or are now covered by the model's `URL_TEXT` claims, which code re-opens. |
| Treating a report's author as a grantee because they committed to a linked repository | A listed reviewer or the milestone's champion can link an author to the grant with `/verify @login`. |
| The test host re-planning the shell commands it was sent and comparing the two | The plan sent to the host no longer contains any commands (see section 5). |
| The on-disk HTTP cache, the JSON Schemas generated from zod, the `check-step` command, and the pre-flight checks | These were either reimplementations of standard library features or developer tooling that is not part of a review. |
| The BLS pairing check of the randomness beacon (600 lines) | The rewrite requires two relays to agree and checks that `randomness = sha256(signature)`. |
| Importing GitHub Actions run artifacts into the evaluation, and file-name folding for macOS and Windows checkouts | These hardened the evaluation gate beyond what the method requires. |
| 222,000 lines of tests | Replaced by tests of the pure functions whose behaviour a user of the code would notice. |

## 3. Conventions

**Language.** The code uses GHC2024 with `OverloadedStrings`. It does not use `OverloadedRecordDot`, `DuplicateRecordFields`, `RecordWildCards`, Template Haskell, lenses outside `Host.Oidc`, monad transformers, effect systems or type-level programming. Record fields have a prefix that names their type (`checkRule`, `checkStatus`) and are read with ordinary accessor functions.

**Pure core, thin IO.** Pure functions make the decisions. Small `IO` functions read from the outside world and pass what they read to the pure functions. When a function needs to read several things, it takes them as arguments or takes a record of `IO` actions (see `Dfreview.Verify.Sources`), so that the decision logic can be tested without a network.

**Errors.** A failure that is part of the domain is represented as `Either Text a` or as a domain value such as `Unverified` or `GateUnknown`. A job that cannot continue throws an exception with `fail`.

**No partial functions.** The code does not use `head`, `fromJust`, incomplete pattern matches or `error`.

**Documentation.** Every module starts with a Haddock paragraph that explains, in plain language, what the module is for. Every exported name has a Haddock comment that explains what it means rather than how it works. Comments inside a function explain why the code does something, where that is not obvious from the code itself.

**Size.** A function should do one thing. If a function is longer than a screen, split it. If a module is much longer than 250 lines, split it.

**Imports.** `Data.Text` is imported as `import Data.Text (Text)` and `import Data.Text qualified as T`. The same pattern is used for `Map`, `Set` and `ByteString`. Other imports list the names they use.

**Regular expressions, Markdown and PDF.** All regular expressions go through `Dfreview.Regex`, which wraps PCRE. Prefer functions from `Data.Text` where they are just as clear. All Markdown parsing goes through `Dfreview.Markdown`, which wraps `cmark-gfm`. No other module parses Markdown or HTML comments. The HTML blocks of a comment are written in Markdown when it is read (`Markdown.Html`), so every rule reads one language. `tagsoup` reads the tags, and only the step from them to Markdown is our own, since no library we found fits. `pandoc` is under the GPL, and it drops videos, hidden comments and marks such as `<TBD>`, or leaves them as HTML. The Haskell binding of `cmark-gfm` cannot write a table. The text of a PDF comes from `Dfreview.Pdf`, which wraps `pdf-toolbox-document`.

**JSON.** JSON instances are derived with `recordOptions` and `enumOptions` from `Dfreview.Json`.

**The bot's wording.** Text that the bot posts follows the prototype's wording where the behaviour is unchanged. It uses plain sentences, does not praise, and does not advise the committee on how to decide. A quote in the fold `What the sources say` is the source's own words, which these rules do not hold.

**Tests.** Tests use `hspec`. There is one spec file per tested module (`test/Dfreview/.../FooSpec.hs`), and each exports `spec :: Spec`. A test should check behaviour of a pure function that a caller would notice. Do not test wiring, text that merely repeats its input, or default values.

**Tools.** `./check <files>` type-checks the given files without producing build output. `./spec Dfreview.FooSpec` runs one spec. `cabal test`, inside `nix develop`, runs all of them.

**Two packages.** The writer is the only program that runs with the GitHub App's token, so it is a package of its own, in `writer/`, with the modules it imports and nothing else. The jobs that hold the token build only that package. The rest of the bot (this folder's `src/`, `app/` and `test/`) depends on it for the modules the two share: the GitHub client, the bot's state, the board, the types of what is written. A module belongs in `writer/` only if the writer imports it; before adding an import to a module there, check that it does not pull in a package the writer's cabal file does not list.

## 4. Modules

Modules are under `src/Dfreview/`, and those that the writer imports under `writer/src/Dfreview/`.

### Types

| Module | Contents |
|---|---|
| `Types.Check` | `Check`, `Status`, `Severity`, `TestCounts`, `findingId` |
| `Types.Milestone` | `Criterion`, `Spec`, `Proposal`, `ReportComment`, `Target`, `Context` |
| `Types.Run` | `Trigger`, `Mode`, `RunInfo`, `BotInfo` |
| `Types.State` | `BotState`, `RunEntry` |
| `Types.People` | `People`, `Person`, `Tagging`, `Grant`, `Capacity` |
| `Types.Gate` | `GateResult`, `Level` |
| `Types.Claim` | `ClaimInput`, `VerifiedClaim`, `Trust`, `Standing`, `Reason` |
| `Types.Verdict` | `Verdict`, `ItemVerdict`, `Assessment` |
| `Types.Evidence` | `EvidenceMap`, `Completeness` |
| `Types.Sandbox` | `Plan`, `QueuedRun`, `PlannedRun`, `RunRecord`, `SandboxResult`, `Signed` |
| `Types.Artifacts` | The records of `checks.json`, `evidence.json`, `investigate.json`, `assess.json` and `manifest.json`, and the model spend in them |
| `Types.Findings` | `Findings`, `Finding`, `Rating`: the file a review step writes (`docs/steps.md`) |
| `Types.Writes` | The files the writer reads and writes (`start.json`, `final.json`, `publish.json`; the type of `board.json` is in `Board`), and the comment, the reaction and the board outcome in them |

### Shared foundations

`Json`, `Toml`, `Regex`, `Text`, `Markdown`, `Page`, `Pdf`, `Fingerprint`, `Config`, `Artifact`, `Process`, `Steps`, `GitHub`, `Http`, `AsOf` and `Job.Env`.

### Everything else

| Module or folder | Contents | Where to start reading |
|---|---|---|
| `Job/` | One module for each job of a review. `Job.Review` runs the whole sequence in one process. | `Job.Review.reviewChain` |
| `Trigger`, `Trigger/` | Decides whether an event starts a run, and whether the run counts against the grantee's daily limit. | `Trigger.decide` |
| `People`, `State`, `Kind`, `Grantees`, `Champion` | Works out who is who on an issue. Reads and writes the bot's state, which is stored in a hidden line of its own comment. | `Trigger.Facts.readFacts` |
| `Spec`, `Spec/` | Reads the milestone's criteria from the approved proposal. `Spec.Page` parses the text once, `Spec.Find` ties the issue to a section, and `Spec.Milestone` gathers what the milestone is judged by. | `Spec.loadSpec`, `Spec.Milestone.milestoneReading` |
| `Gates`, `Gates/` | The committee's gates, which are configured in `config/gates.yml`. | `Gates.runGates` |
| `Checks/`, `Workspace`, `Registry` | The code checks that are run on a delivery. | `Job.StaticAnalysis.staticAnalysisJob` |
| `Evidence/` | Checks the report against `criteria/evidence-checklist.json`. | `Evidence.Decide.decideWith` |
| `Agent/` | The loop that talks to the model, the tools the model can call, and the four model passes. | `Agent.Loop.runPass` |
| `Verify/` | Confirms the model's claims and applies the rules that a verdict must satisfy. | `Verify.Claims.verifyClaim`, `Verify.Verdicts.checkVerdict` |
| `Sandbox/` | Plans builds and tests, and runs them in Docker containers under gVisor. `Sandbox.Names` holds the names, labels and addresses that the session and the host commands share. | `Sandbox.Plan.planAll`, `Sandbox.Session.runSession` |
| `Host/` | The service that runs on the test host. | `Host.Server` |
| `Host/Admin/` | The commands that set up, check and clean the test host: the firewall, the slice, the images, the reaper, the LocalNet pins. Another starts a LocalNet like a review's for a person to enter. Pure functions decide; a thin layer runs `docker`, `iptables` and `systemctl`, never through a shell. | `Host.Admin.Setup.setup`, `Host.Admin.Check.checkHost` |
| `Post/` | Re-checks every cited source, writes the comment, and applies the posting policy. | `Job.Verify.verifyJob` |
| `Write/`, `Board` (in `writer/`) | The writer, and the code that reads the project board and sets the Status on it. | `Write.Main` |
| `Marks` | Counts the `/wrong` marks that reviewers leave on a report. | `Marks.summarize` |
| `MonthlyTotals` | Adds up the reviews, builds and model spend of each month from the run manifests. | `MonthlyTotals.costLines` |
| `Eval/` | The held-out evaluation. | `eval/METHOD.md` |

## 5. Design decisions that differ from the prototype

**Each confirmed claim records what it can support.** When code confirms a claim, it also assigns the claim a *standing*:

- `Observed`: a fact the bot read or ran itself, from a source that the team could not have changed after the report. For a page that is itself what an item asks for, or another project's page that shows the integration or the use asked for (`DELIVERED_PAGE`), which can change after the report, the fact is that the bot read the quoted words there on the day of the review.
- `Failed`: the source shows a failure, such as a failing test or a version published after the report.
- `Stated`: somebody's word, such as a sentence in the delivery report or in a comment by another account (`COMMENT_TEXT`).
- `Unverifiable`: the model's explanation of why something could not be checked.

The verdict rules look at standing, at whether a run could show anything of the delivery, at whether the review read a delivery report and, for a few rules, at the kind of a claim and the reason it gives. A "Met" verdict needs at least one `Observed` claim and no `Failed` or `Unverifiable` claims. A "Can't verify" verdict needs an `Unverifiable` claim. "Partly met" and "Not met" cannot rest on something that the review itself was unable to run, or on `Unverifiable` claims alone. Without a delivery report no item is "Not met", since nobody has said what was delivered.

**A delivered commit must be shown to predate the report.** Commit dates are set by the committer and prove nothing. For each delivered commit, the bot looks for proof that the commit existed when the report was posted or last edited: its full hash in the report, which nobody can write before the commit exists, or a time recorded by GitHub (a push, a check suite or a merge). The result is stored in `Target.targetBeforeReport`. If it finds neither, claims about that commit are `Stated` rather than `Observed`, so they cannot support a "Met" verdict. For a commit that the report names, the `MS-REF` check says whether GitHub's records show nothing or could not be read.

**What changed since the grant is a list that shows the model where to look.** Some criteria ask to add to something or to improve it, and the delivered code alone does not show whether that happened. The model's `list_changes` tool gives GitHub's own comparison of two versions of a delivered repository: the files, each with how many lines it gained and lost, and the commits (`Agent.Tools.Changes`). When the model names no versions, the comparison goes from the day on which the proposal was merged to the delivered commit. That day stands for the last commit dated before it, and the committer sets that date, so no rule of code rests on the list. A claim can quote it from the comparison's page on GitHub. Like any page of a delivered repository, that page is the team's word (`Stated`).

**The plan sent to the test host contains no commands.** The jobs on GitHub send the test host `start.json`, `checks.json` and `queued.json`. For its runs it takes from them only the delivered commits, the package versions the report claims, and the runs the model asked for. Each requested run is a template name plus arguments (`QueuedRun`). The host builds every command itself (`Sandbox.Plan`). The prototype sent shell commands and had the host rebuild and compare them; that step is no longer needed.

**Web pages are read through a single function.** The model's `read_page` tool and the claim checker both use `Sources.sourcePage`. The model is shown a long page in parts of 20,000 characters, and a claim may quote any of them. The first part comes with the addresses to which the page links, so that the model can go on to them (`Agent.Tools.Answers.pageAnswer`). The verify job reads each cited page again. The page of a pull request starts with the files that it changes, which the function asks of GitHub's API, since the page names them only to a reader with scripts (`Page.Pull`). While a pull request is open they come without their counts of lines, which the next push changes. The changes themselves are at the address of the pull request with `.diff` after it. The page of a comparison starts with its files and commits in the same way. For a video on YouTube that function gives the title and the channel, which it asks the site for, since the video's own page may name neither, and the day and the description, which that page holds for its script (`Page.Video`). A day without its year, such as "Streamed live 2 hours ago", is left out, since it reads otherwise the second time. For a post on X it gives the words, the author and the day, which it asks X for, since the post's page shows none of them without scripts (`Page.Post`). For a document on Google Docs it gives the text, which it asks Google for in the same way (`Page.Document`). Of a PDF it gives the text of the pages and nothing of their pictures. GitHub's page of a PDF shows no word of it without scripts, so there the function opens the file. `read_file` gives the text of a PDF in a delivered repository in numbered lines. GitHub shows no such lines, so for a claim on them the comment says that they are lines of the PDF's text and links the whole file, when the file's name ends in `.pdf`. The description of `read_page` tells the model that it sees no more of a video, a post or a PDF. The text itself holds only what the site gave, since a claim may quote it.

**There are two run modes.** `review` is a normal review. `measure` checks every criterion but posts nothing; it is used for the evaluation. A run counts against the daily limit when someone in the grantee set started it. The limit is three such runs per issue per UTC day. When the bot comment's state cannot be used, every run of the issue that day counts, unless the daily pass started it.

**The test host's key is stored as raw bytes.** Each entry in `config/test-host.json` contains the 32 bytes of an Ed25519 public key, encoded in base64.

**Another amount than the proposal's is shown, not judged.** When a line of the delivery report about funding or payment gives amounts of Canton Coin that stand nowhere in the proposal, the comment gives them under its header, beside what the proposal sets for the milestone and with a link to each line (`Checks.Amounts`). The grant's total and the amounts of its other milestones stand in the proposal, so a report may name them. A line that names another milestone is passed over, and so is an amount under 10,000 CC, which is a fee or what a test paid. Where the proposal sets no amount for this milestone alone, after a label or in a table's cell, or sets one for each month, the comment says nothing.

**Links are checked after the comment is written.** The code that writes the comment creates a link only for a source that the final check confirmed, for a page on GitHub that a gate read, for the page on GitHub or on a package registry that a code check names, for the line of the proposal where a criterion starts when the comment cuts its text, for the lines of the report and of the proposal whose amounts of Canton Coin differ, for the last comment that the grantee posted without a link or a picture when no delivery report was found, and for the page of the review's own run, whose artifacts hold the logs of the test runs that the sandbox job could fetch, and shows every other address as inline code or as text that GitHub does not link. `Post.Policy.linkProblems` then parses the finished comment the way GitHub would. If the comment would link to anything else, the verify job fails.

## 6. Security properties

The design is meant to guarantee the following.

- **No job holds both model access and a write credential.** The writer is a separate program. It posts what `start.json` and `final.json` contain, after checking them again, and in the `ack` job a reaction or the status line for a delivery report by an account not linked to the grant.
- **A job cannot silently alter another job's output.** A job reads another job's file only if the file matches the digest that the other job published as its output.
- **The model cannot assert a fact.** It can only name a location. Code opens the location to confirm the fact, and the verify job opens it a second time before anything is posted.
- **Text from a submission or from the model cannot inject content into the comment.** All such text is escaped. The comment begins with an HTML comment marker, so it cannot trigger a command in another bot. The main comment mentions nobody. Only the short "cc" comment tags people, and only the champion or people on the tagging list.
- **The bot's write to the project board is narrow.** It is a single mutation of a single field. The bot never moves an item into or out of the columns that `config/board.json` forbids, and a change that a person made after the bot's last write stands until the delivery report changes after it.
- **The test host is never sent a command.** It works out what to run from commits, package versions and template names, and it signs each result for one specific plan.

## 7. The agent framework, the tolerance and the limits

The approved proposal leaves the agent framework, the tolerance and the monthly limits to the Milestone 1 design note, which is this page.

**The agent framework is FTP's own review harness, rewritten in Haskell.** It is the loop that talks to the model (`Agent.Loop`), the tools the model can call (`Agent/Tools/`), the checks of the model's claims (`Verify.Claims`) and the rules for a verdict (`Verify.Verdicts`). The bot uses no outside framework, because its harness enforces two rules that a review depends on. The model only names the location of a fact, and code opens it (section 6). All the model passes of a review share one budget, and no turn starts that could cost more than is left. The bot uses one model provider, Anthropic (`Agent.Model`).

**The tolerance is 5 percentage points of agreement.** The evaluation gate in CI fails a change to the bot's instructions or model when agreement per criterion is more than 5 points below the baseline, or when the bot catches at least 2 fewer sent-back milestones. The baseline is set from the first graded run of the evaluation. Until then the gate has nothing to compare a change with. The numbers are in `config/limits.json`, and section 8 of `eval/METHOD.md` describes the gate.

**One review is limited to 120 minutes and USD 25 of model spend.** It may also make at most 12 runs on the test host, 8 that the bot plans and 4 that the model asks for. `config/limits.json` holds these and the other limits of a review. Those of the model leave room above what the reviews of 30 past milestones used with Claude Opus 5.6, about USD 6 on average and USD 12 at most by the prices in `config/prices.json`. The others are provisional until measured ones replace them. When the bot's own runs leave out folders of a delivered repository that hold a project, the comment names up to three of them under the runs and counts the others. Folders of test material, such as those in `src/test` or in `fixtures`, are not among them. When Daml packages are left out for want of a DAR or of their source, the comment says what each of them lacks, as far as the 400 characters of that line reach. The model reads all of it.

**The provisional monthly limits are 35 reviews, 420 builds and USD 525 of model spend.** They stand under `month` in `config/limits.json`. A month with more reviews (the proposal calls them runs), builds or model spend triggers a re-scope with the committee. The proposal names only runs and builds, and the limit on model spend is the prototype's addition. The numbers come from the prototype's design: 35 is the top of its estimate of 20 to 35 reviews a month, and the other two are 35 times 12 runs and USD 15, where each run counts as one build. USD 15 is about two and a half times what one of those 30 reviews used on average. They stay provisional until the committee answers question 24 of `docs/committee-questions-m1.md`, which also asks whether measurement runs and reruns of the evaluation count.

**A month is counted from the run manifests.** Each review leaves a `manifest.json` with its number of builds, its model spend and how it ended, and the review workflow keeps it for 90 days. Its number of builds also counts the runs that the test host recorded as not run. `dfreview costs` adds the manifests up by the UTC month in which each run started, and says when a total is above its limit (`docs/deploy.md`). Every run counts as a review, however it ended, except a measurement, which has a line of its own. The bot does not stop at the monthly limits.
