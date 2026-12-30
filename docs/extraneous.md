# Why the dropped features are extraneous

`docs/comparison.md` marks some features of FTP's prototype as extraneous: the approved proposal does not ask for them, and they do not protect the review enough to justify their cost. This page argues each case. `docs/parity-plan.md` covers everything else the Haskell bot lacks.

Each entry says what the feature did, what it cost, why the bot does not need it, what covers the risk it guarded against, and what evidence would change the judgement. One entry is marked **arguable**, the gates-only refresh in entry 3: the case for dropping it is weaker, and it should be the first to revisit. Entries 7 and 16 were marked so too, and their cheap forms are back.

Quotes marked P are from the approved proposal. Line counts are of the prototype's source, without tests.

The same reasoning recurs, so it is stated once here:

- **The model is not trusted, so its inputs need less defence.** Every fact behind a verdict is a location that code opens, and the verify job opens it again. A feature whose purpose is to stop the model being misled about a fact guards something a second mechanism already guards.
- **A person reads every report and decides.** P: "The bot cannot vote, approve or pay." The bot's errors cost a reviewer's time, not a wrong payment.
- **The grantee is not anonymous.** A team that plants a trick in a public delivery report leaves the evidence in the issue's edit history, in front of the committee that pays it.
- **Code that nobody can review is itself a risk.** The Security SIG must review the workflow. Ninety thousand lines cannot be read, and a defence nobody has read is not known to work.

## 1. The hand-written Markdown parser, HTML tokenizer and Unicode tables

- **What it did:** `markdown/*` (6,500 lines), the HTML tokenizer in `refs.ts` (about 950 lines), the 2,125-name entity table and generated Unicode range and case-fold tables. Together they re-implemented GitHub's Markdown rendering so the bot could tell which text a person sees, which is hidden, and what a link's target is.
- **Why extraneous:** GitHub renders Markdown with `cmark-gfm` and publishes it. The Haskell bot calls that library (`Dfreview.Markdown`). A re-implementation can only be as right as the original or worse, and FTP's own triage rates this code as about 10% essential and "the single largest source of delete-able code".
- **What covers the risk:** the parser GitHub itself uses, plus `Post.Policy.linkProblems`, which parses the finished comment and fails the job on any link it did not expect.
- **What would change this:** a text that `cmark-gfm` and github.com render differently in a way that hides or shows text. GitHub applies a sanitizer after `cmark-gfm`. The Haskell bot has none, and reads the words of raw HTML, and of its tags the links and the pictures. The HTML blocks of a comment it writes in Markdown first, about 430 lines over TagSoup. `zenacy-html`, a parser by the rules of the browsers, was tried in its place and left out, since a comment of 65,000 ampersands used up 4 GB of memory.

## 2. Holding every text to GitHub's rendered page

- **What it did:** `held.ts` (1,525), `page.ts` (825), `pages.ts`, the page recorder and watcher (485) and an emoji table. For every text the model reads, the bot fetched GitHub's HTML of it, aligned its own reading word by word with the page, and removed words the page does not show.
- **Why extraneous:** this was a check of the hand-written parser against the real renderer. With GitHub's own parser there is nothing left to check against. It also cost a rendering request per text and depended on the exact HTML GitHub emits, which changes without notice: the recorder and watcher existed to detect that.
- **What covers the risk:** REF-HIDDEN still reports hidden text, now from the source (`Checks.Hidden`): HTML comments and the invisible characters it names. Markdown reaches the model without its HTML comments, and every text without its invisible characters.
- **What would change this:** the same evidence as entry 1.

## 3. Deferred runs, gates-only refreshes and merging cancelled runs

- **What they did:** a run over the prototype's global daily cap was stored in the bot's state and started by the next daily pass. When a gate's inputs changed but the report had not, the daily pass re-ran only the gates and rewrote that part of the comment. When a newer event cancelled a queued run, the newer run took over the older one's starters and trigger. About 500 lines across `trigger.ts`, `route.ts` and `start.ts`, plus state fields.
- **Why extraneous:** P: "A daily pass catches any report the bot missed and skips unchanged ones." The proposal's rule is simple: a changed report is reviewed, an unchanged one is skipped. A deferred run is unnecessary because the daily pass already finds a report that has no review. Merging cancelled runs mostly affects which names the report credits for starting it. One part is back, since without it a request was lost. When a newer run cancels one that waited for a listed reviewer's `/verify`, its start does what that `/verify` asks (`Job.Start`). It reads the `/verify` from the issue's comments, so the state has no field for it. These three features are also why the prototype states its trigger rules three times.
- **What covers the risk:** a run that its start refuses says why in the status line of the bot's comment, when the issue has one. A listed reviewer can rerun at any time with the label or `/verify`, within the bot's limit on the reviews of a day.
- **Arguable: the gates-only refresh.** Without it, the gate lines of a posted review go stale: if the champion endorses a day after the review, the comment still says the gate is not passed until someone reruns. If reviewers find that misleading in practice, the cheap fix is to have the daily pass rerun the whole review when the gate hash changes, not to bring back a second kind of run.

## 4. Grantees by commit authorship

- **What it did:** a report author who was not otherwise known as a grantee was accepted if they had committed to a repository the merged proposal links (`grantees.ts`, about 200 lines with contributor paging).
- **Why extraneous:** it is a guess about identity made from data the team controls. Commit author fields are free text, and a linked repository may have many outside contributors. The proposal names three sources of authority: the grantee, listed reviewers, and lists in the Fund's repository.
- **What covers the risk:** the proposal PR's author and commit authors, `grantees.yml`, and `/verify @login` by a listed reviewer or the milestone's champion. A report from an unknown account gets a status line telling the team what to do while the grantee set has no report on the issue and the bot comment shows no review running and has room for the line.
- **What would change this:** many first reports arriving from accounts that are none of these, so that reviewers spend real time linking them. Question 13 asks the committee.

## 5. MS-DEADLINE, REF-QUOTE, RULES-STALE, the coverage report and the local Markdown report

- **MS-DEADLINE** compared the delivery date with the proposal's estimate. Its own description says "local report only": it never appeared in a posted review. The proposal asks for no deadline check, and lateness is the committee's business.
- **REF-QUOTE** checked that text quoted beside a link appears at that link. It is the reason for the HTML tokenizer of entry 1. The model's `URL_TEXT` claim does the same job where it matters: when a verdict rests on a page saying something, code fetches the page and finds the quote, twice.
- **RULES-STALE** disabled a check when the sentence of the Fund's documents that justified it no longer appeared there. No check in this version is tied to a quoted sentence, so there is nothing to go stale. A rule change is a pull request to the bot.
- **The coverage report** matched acceptance items to links by word overlap, a heuristic the evidence check replaced. **The local Markdown report** was a second renderer for developers; the posted comment has its own.
- **What would change this:** reviewers asking for a lateness line in the report. It would be a few lines in the gates, not a rule engine.

## 6. Verdict parts, gaps and overlaps

- **What they did:** a criterion could be split into parts, each with its own verdict and claims, with rules for labels, for gaps between parts and for overlapping parts (`verify/parts.ts` 432 lines, and about a third of `verdicts.ts` and of the renderer).
- **Why extraneous:** P: "It marks each one met, partly met, not met or can't verify, with a one-line reason." "Partly met" with a reason that names what is missing says what parts said, in the form the proposal specifies. Parts tripled the rules a verdict must satisfy and the number of lines a grader marks, which makes the 85% target harder to measure consistently.
- **What covers the risk:** the reason line, and the cited claims under each verdict.
- **What would change this:** graders reporting that "partly met" hides which half was met.

## 7. Comparing the delivery with the code at grant approval — back in its cheap form

- **What it did:** `review/baseline.ts` (319 lines) found the commit a delivered repository was at when the grant was approved and listed the files that changed since, so a claim could be marked as resting on code that existed before the grant.
- **Why it was dropped:** the proposal does not ask whether work is new, only whether each criterion is met by the delivered work. Finding the baseline is unreliable (many repositories are created after approval, or moved), and the prototype's triage notes "many null cases".
- **Why it is back:** about a third of the approved proposals have a deliverable that begins with a word such as add, extend, improve or upgrade. The delivered code alone does not show whether that happened, so old code can pass for the milestone's work.
- **What is back:** a tool with which the model asks for that list (`Agent.Tools.Changes`), and no claim attribute. This entry used to name a code check as the cheap way back, the share of delivered files unchanged since the proposal was merged. Such a share says nothing about a single criterion, and the list names the files. `list_changes` gives GitHub's own comparison of two versions of a delivered repository: the files, each with how many lines it gained and lost, and the commits. When the model names no versions, it compares the last commit dated before the day on which the proposal was merged with the delivered commit. The committer sets that date, so the list shows the model where to look, and a claim that quotes it is the team's word, which supports no Met alone. A repository whose first commit is dated later has no such commit, and the tool says so.

## 8. Decision-word grammar, confusables tables and comment lexers in the wording check

- **What they did:** `verify/wording.ts` (1,176 lines) checked each sentence the bot writes: a table of look-alike Unicode characters, grammar to tell "works" the verb from "works" the noun, dash rules and guards against slow regular expressions. `verify/absence.ts` (949 lines) proved a name absent from code using per-language comment lexers, down to JavaScript regex literals.
- **Why extraneous:** the rule is P: "The report never recommends approval." The threat is that hidden text makes the model write a recommendation that slips past a word list by using look-alike letters. That requires the model to follow an injected instruction and to encode its output, in a sentence of at most 200 characters, shown beside its sources, to a reviewer who knows the bot does not decide. FTP's triage rates the file as 25% essential and calls the rest "adversarial paranoia".
- **What covers the risk:** a list of banned words and phrases, a ban on links and mentions, and escaping of everything posted. The check reads a sentence after Unicode's compatibility decomposition and refuses a letter outside ASCII, so it needs no table of look-alikes.
- **For the absence search:** a name that appears only in a comment a reader sees is still reported as present, with its line. The reviewer sees where. Lexing eleven languages to say "absent" more often adds little.
- **What would change this:** a posted report in which a banned word got through.

## 9. Per-language comment masking, Git LFS and `export-ignore` in the README-settings check

- **What it did:** most of `milestone/names.ts` (3,751 lines): masking comments and strings in a dozen languages (Ruby and PHP here-documents, Groovy slashy strings, Nix strings, `#if 0`), 2,000 lines of readers of how each ecosystem reads a setting, and reconciliation of the downloaded archive with `.gitattributes`, LFS pointers and `export-ignore`.
- **Why extraneous:** P asks for one check, "whether the README's settings match the code". A whole-word search for each documented name in source files answers it, except in a file that reads the name only with a prefix, as `CANTON_TEST_CLIENT_ID` for `CLIENT_ID`, and writes it short in a message; such a file is passed over. One pattern for all languages tells a setting that the README only names from a constant or an error code (`Checks.Names.usesAsSetting`). Masking comments changes the answer only when a setting is named in a comment and nowhere else, and LFS matters only when source code is stored in LFS. FTP's triage rates the file as 15% essential.
- **What covers the risk:** the check reports where it found each name, so a reviewer can see a hit in a comment.
- **What would change this:** Phase E of the parity plan compares this check's results on real deliveries. A pattern of wrong results there justifies a narrow fix for that language.

## 10. The test host rebuilding and comparing every command

- **What it did:** the jobs on GitHub sent the host a plan containing shell commands. The host planned the same runs again from the same inputs and ran a step only if its own command was identical (`host/rebuild.ts`, 293 lines, plus the plan's command fields).
- **Why extraneous:** it defended against a design choice. In the Haskell bot the plan carries no commands: only delivered commits, claimed package versions and runs named by template and arguments. The host builds every command itself, so there is nothing to compare, and the property holds by construction: "the test host is never sent a command".
- **What would change this:** nothing; this is strictly simpler and at least as strong.

## 11. The refused-variable table, the hand-built certificate and the YAML-subset checker

- **The refused-variable table** (about 500 lines of `sandbox/env.ts`) listed environment variables a run may not set, per tool. The prototype let a requested run set a variable to any text a cited line gave it, so it needed the table. Here a run can only give a variable the value of a variable of `localnet.env`, by name (`Sandbox.Templates.localnetExports`): the value is never text from the model or the team. Five names that would break the run's own tools are refused, and so is every name that starts with `LD_` or holds anything but capital letters, digits and `_`. A run sets at most 12 variables.
- **The hand-built X.509 encoder** (about 40 lines) wrote a certificate in DER by hand for the proxy. A standard tool does this.
- **The YAML-subset checker** (`unreadYaml`, about 250 lines) existed so that the host could read `REVIEWER_SHA` from the Fund's workflow file line by line and be sure no YAML trick hid another value. The need is real (the host should know the pinned commit), but the mechanism is not: C2 of the parity plan puts the commit in the plan, which the OIDC audience already binds.

## 12. Adversarial log reading in the session

- **What it did:** about 700 lines of `sandbox/session.ts` (`ownBytes`, `ownPieces`, `lineCutter`) worked out which bytes of a log the harness wrote and which the team's code wrote, so a test could not print a line that looked like the harness's.
- **Why extraneous:** the Haskell bot records whose word each fact is. A line a test prints is the grantee's word (`Harness` against `Grantee`), and the exit code of a run comes from Docker, not from the log. The exit code of a Node or Cabal build step is read from a line of the log that the review's own command prints, because the tests run after a failed build (`Sandbox.Output.failedBuild`).
- **What is still exposed:** test counts are read from the log, so a suite that prints a passing summary looks like a passing run. `docs/threat-model.md` records this under T14. The prototype's byte accounting did not close that either: a test runner's summary is written by the team's process.

## 13. File-name folding and Git plumbing in the evaluation guard

- **What it did:** most of `eval/guard.ts` (1,608 lines): folding file names as macOS and Windows would, so a held-out issue number could not hide in a file whose name differs only in case or Unicode form; symlink and submodule checks; parsing of Git's quoted paths.
- **Why extraneous:** the guard runs in CI on Linux, on a checkout of a pull request that people review. Its purpose is to stop a maintainer from accidentally citing a held-out issue. Someone who wants to cheat the evaluation has easier ways than a file name, and the defence against that is the public history and the grader, not the guard. FTP's triage rates the file as 12% essential.
- **What covers the risk:** `Eval.Guard` scans the prompts, knowledge, criteria and config for held-out numbers and fails CI.

## 14. Developer tooling: pre-flight checks, generated JSON Schemas, `check-step`, the HTTP cache

- **Pre-flight checks** (`pipeline/preflight.ts`, 475 lines) told a developer what a one-machine review needed (Node version, Docker, sudo). `dfreview-host check` covers the host; the rest is a README section.
- **Generated JSON Schemas and `check-step`** (`steps/check.ts`, 1,423 lines) defined a file format for Milestone 2 review steps written outside the bot. That is a Milestone 2 design question, and the Haskell types with their JSON instances are the schema of every file a job writes. A first version of that format is now such a type, `Types.Findings`, and `dfreview check-findings` reads a step's file with it (`docs/steps.md`).
- **The on-disk HTTP cache** (most of `http.ts`) re-implemented HTTP caching to spare rate limits during development. The three model jobs and the verify job each fetch a source at most once by design, and the fetch of the verify job must not come from a cache.

## 15. The size of the test suite

The prototype has 222,000 lines of tests, 2.4 times its source. Most of them pin the features above: exact wording of notes, the parser against recorded pages, each refusal string. They do not transfer, because the code they pin is gone. The Haskell tests cover pure functions whose behaviour a caller would notice.

That is not an argument that the Haskell bot is tested enough; it is not. The missing tests are of a different kind: more parsers against answers GitHub really sends, and the sandbox against real logs. Phases B and E of the parity plan produce them.

## 16. The cited line of a requested run — back in its cheap form

- **What it did:** every run the model asked for named a file and a line of the delivered repository, and each argument of the run had to appear on that line: the flags of `cargo run`, the make target, the script's path and its arguments. The test host built the command again from that line (about 500 lines of `agent/runs.ts`, and most of `host/rebuild.ts`).
- **Why it was dropped:** it guarded two things. The first was the command line, which here is a fixed template whose arguments code checks, so no line is needed to make it safe. The second was that the bot runs what the team says to run, not what the model picks. A run the model picks cannot hurt the delivery's verdicts easily: a run that exits with an error is reported as "could not be verified", never as a finding against the delivery, unless its own tests fail or its code does not compile (`Sandbox.Output.classify`). A run that passes without counted tests is supporting evidence only, unless it is a build.
- **What covers the risk:** a script must be a file of the repository at the delivered commit, a make target must have a rule in the root Makefile, and the review's comment shows each command that ran.
- **Why it is back:** the proposal says the bot "follows the team's build, test and demo steps". Without a cited line, only the tool's description asked the model to do so, and a run of a script the team never mentioned could give a real but unasked-for finding when its tests failed.
- **What is back:** one pure check in `request_run` (`Agent.Tools.Decide.citedStep`). A run with arguments cites one line of a file of its repository, of the delivery report, of another comment of the team's or of the proposal, numbered as a claim on it is, and each argument must be a word of that line as a reader sees it, as must a name of its tool, for a shell script its path. Lines that a backslash joins into one command count as one line, and a path in the folder of a Daml package, such as that of its DAR, names the folder. A run without arguments is the toolchain's own command and cites none. The citation is kept in `investigate.json` by the run's id, and the run's line in the comment names it. The plan is unchanged, and the host rebuilds nothing.

## Summary

| Feature | Prototype lines, about | Verdict |
|---|---|---|
| Markdown parser, HTML tokenizer, tables | 8,000 | Extraneous: use GitHub's parser |
| Holding texts to GitHub's page | 2,900 | Extraneous: checked the hand-written parser |
| Deferred runs, cancelled-run merging | 400 | Extraneous, but for a listed reviewer's waiting `/verify` |
| Gates-only refresh | 150 | Arguable: gate lines can go stale |
| Grantees by commit authorship | 200 | Extraneous: `/verify @login` |
| MS-DEADLINE, REF-QUOTE, RULES-STALE, coverage, local report | 1,500 | Extraneous |
| Verdict parts, gaps, overlaps | 900 | Extraneous: the proposal specifies one verdict |
| Baseline at grant approval | 320 | Back in its cheap form: a tool lists what changed since, and no rule of code rests on it |
| Wording grammar and confusables; absence lexers | 1,500 | Extraneous: the check refuses look-alike letters |
| Comment masking, LFS, `export-ignore` | 3,000 | Extraneous; test in Phase E |
| Host re-plan and compare | 300 | Extraneous: no commands in the plan |
| Refused variables, X.509, YAML checker | 800 | Extraneous |
| Byte accounting of logs | 700 | Extraneous; T14 remains open in both |
| Guard file-name folding and Git plumbing | 1,200 | Extraneous |
| Pre-flight, schemas, `check-step`, HTTP cache | 2,300 | Extraneous |
| The cited line of a requested run | 800 | Back in its cheap form: each argument a word of a cited line |
