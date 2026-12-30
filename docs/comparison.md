# Comparison with FTP's prototype

This page compares the Haskell bot in this repository with FTP's TypeScript prototype (`dev-fund-reviewer-main`, version 0.2.0), feature by feature. For each feature it says what each version does and whether the feature is required by the approved proposal, worth having for a reason the proposal does not give, or extraneous. For each major feature it also assesses the quality of the code and how easy it is to review. Improvements that follow from this comparison are listed in `TODO.md`.

"The proposal" is `2026-10-FTP-dev-fund-reviewer.md`, approved on 16 November 2026. Quotes from it are marked P.

Two pages follow from this one: `docs/parity-plan.md` plans the work on everything required or worth having that this version lacks, and `docs/extraneous.md` argues why each feature marked extraneous is.

## The two codebases

| | Prototype | Haskell |
|---|---|---|
| Source, without tests | 92,000 lines of TypeScript | about 52,000 lines of Haskell |
| Tests | 222,000 lines in 337 files | 32,000 lines; 891 of the examples are cases recorded from the prototype's own tests (551 proposals and issue bodies, 330 test logs, 10 event payloads) |
| Largest files | `milestone/names.ts` 3,751, `refs.ts` 3,629, `milestone/attestations.ts` 3,043, `agent/tools.ts` 2,912, `evidence/complete.ts` 2,404 | `Checks.Delivered` 824, `Sandbox.Output` 678, `Evidence.Artifacts` 626, `Evidence.Signals.Report` 573; 60 modules are over the 250-line target |
| Markdown | A hand-written CommonMark parser and HTML tokenizer, about 8,000 lines with generated Unicode tables | `cmark-gfm`, GitHub's own parser, behind `Dfreview.Markdown` |
| Run against real systems | Backtests on 12 closed milestones (`docs/history/backtest.md`); the sandbox and host scripts ran on FTP's host (`docs/history/test-host-measurements.md`) | Dry runs with the model off and on (`dfreview review 554 --dry-run`), measurement runs with the model on the same 12 milestones and on 18 more, 17 of these only through Claude Code in place of the model's API (`docs/calibration-result.md`), and sessions with a LocalNet on a test machine and on Obsidian's test host. Both workflows of a test repository with a GitHub App and a board, with the model off and on, and with a test host under Docker and gVisor |
| How it was written | By FTP, over many revisions, with an AI assistant | First written by fast language models from fixed types and interfaces, then reviewed by hand; the review found defects in every part it covered (`TODO.md`) |

The last two rows are the most important difference. The prototype is large and over-defended, but it has met real data. The Haskell version is about half the size and much easier to read, but it has written only to a test repository, it has reviewed past milestones only in dry runs and measurement runs, and it is only as good as the hand review that followed the fast models.

## Classification

- **Required:** the proposal asks for it. This means Milestone 1 unless another milestone is named.
- **Worth having:** the proposal does not ask for it, but it protects the review, its users or the measurement. The reason is given in brackets.
- **Extraneous:** neither. It costs reading time and maintenance and does little.

## Summary

| Feature | Class | Prototype | Haskell |
|---|---|---|---|
| Starting a review: report, edit, label, command, daily pass | Required | Yes | Yes |
| Three charged runs per issue per day | Required | Yes | Yes |
| Daily limit on reviews of all issues | Worth having (cost) | Yes; counts the runs that went on, and holds the others for later | Yes; counts every dispatched run, and leaves the others to the daily pass |
| Deferred runs, gates-only refresh, merging cancelled runs | Extraneous | Yes | No, but for a listed reviewer's waiting `/verify` |
| Fund-side lists: reviewers, tagging, grantees | Required | Yes | Yes |
| Grantee from commit authorship | Extraneous | Yes | No; `/verify @login` instead |
| Gates: champion, vote, dependencies, from `config/gates.yml` | Required | Yes | Yes |
| Reading the approved proposal's criteria | Required | Yes, by layout and keyword | Yes, by the same rules and eleven more; agrees on 535 of 551 recorded cases, and the 16 others have listed reasons |
| Code checks: links, files, license, CI, versions, README settings | Required | Yes | Yes |
| Attestations exist and come from the named account (AT-ATTEST) | Required (REQ-3) | Yes | Yes |
| Test logs trace to the delivered commit (AT-TRACE) | Required (REQ-4) | Yes; of a linked CI run only the commit, and only while GitHub keeps its log | Yes, also from the CI record |
| Delivered commit predates the report | Worth having (integrity) | Yes | Yes, as a claim standing |
| Hidden text in the report (REF-HIDDEN) | Worth having (injection) | Against GitHub's rendered page | From the source, with `cmark-gfm` |
| Deadline, quote and stale-rule checks (MS-DEADLINE, REF-QUOTE, RULES-STALE) | Extraneous | Yes | No |
| Evidence checklist and the evidence stop | Required | Yes | Yes |
| Model passes: evidence, investigate, runs, refute | Required | Yes | Yes |
| Claims as locations that code reads | Required | Yes | Yes |
| Verdict parts, gaps and overlaps | Extraneous | Yes | No; one verdict and one reason |
| Wording rules for the bot's sentences | Required (P: "never recommends approval") | Grammar, a table of look-alike letters, comment lexers | A list of words and phrases, read past look-alike spellings with Unicode's own decomposition; a letter of another alphabet is refused |
| Verify job re-reads every source | Required | Yes | Yes |
| Posting policy and the separate writer | Required | Yes; the writer needs no package | Yes; the writer is a package of its own, of 21 modules and 15 packages |
| Board Status | Required | Yes | Yes |
| Test environment: gVisor, two phases, approved sources | Required | Yes, measured on a host | Yes, run on a test machine and on Obsidian's test host |
| Runs for demo steps (`cargo run`, a Makefile target, a repository script) | Required (P: "build, test and demo steps") | Yes, 13 templates, each held to a cited line | Yes, 15 templates, of which all but `cargo_build`, `pytest`, `maven_test`, `gradle_test`, `sbt_task` and `cabal_test` have been used in dry runs on past milestones; each argument a word of a cited line |
| LocalNet with test parties | Required, including 3 measured milestones that need one | Yes, run on a host | Yes, run on a test machine and on Obsidian's test host, for one project |
| Test host service, OIDC, signed results | Required in effect (P: Obsidian hosts it) | Yes | Yes, run with real GitHub OIDC tokens on a test machine and on Obsidian's test host; the token check is a library's, the queue survives a restart, and the host takes only plans of its own commit |
| Host rebuilds and compares the plan's commands | Extraneous once plans carry no commands | Yes | No; the host builds every command |
| Host admin tooling | Required in effect | Shell scripts, run on a host | Haskell (`Host.Admin.*`), run on test machines, and in part on Obsidian's test host |
| Held-out draw, ledger, guard, tolerance gate | Required | Yes | Yes |
| Composition check of the Milestone 1 measurement | Required | Yes | Yes (REQ-2); LocalNet runs read from the run folder, not from the grader |
| Grader sheets: blind, then reveal | Required | Yes | Yes |
| BLS check of the beacon | Worth having (proof of the draw) | Yes, 600 lines | No; two relays and a hash |
| Importing runs from Actions artifacts | Worth having (provenance of measured runs) | Yes | No, because people outside both teams start the runs on other grants' milestones (`eval/METHOD.md`) |
| `/wrong` marks and acknowledgement | Required | Yes | Yes |
| Marks export (`marks.jsonl`) and cost reports | Worth having (calibration, re-scope) | Yes | Yes; the export without some fields, the reports without the price check |
| Measurement under a cutoff | Required (P: "sees the issue only up to the team's delivery comment") | Body, title, comments | Body, title, comments, package versions, releases, later issues and pull requests elsewhere |
| Model credentials by federation | Worth having (no stored key) | Yes | No; stored key |
| Headless browser, code and security review | Milestone 2 | Step contract only (`steps/`) | Step contract only (`docs/steps.md`) |
| Pre-flight checks, page recorder, generated schemas, HTTP cache | Extraneous | Yes | No |

## Features

### 1. Starting a review and counting runs

**Required.** P: "A review starts when the grantee or a listed reviewer posts or edits a delivery report. A daily pass catches any report the bot missed and skips unchanged ones. A listed reviewer or the grantee can start or rerun a review with a label or command … The grantee gets three runs a day, report edits included."

- **Prototype** (`trigger.ts` 1,378, `pipeline/route.ts` 1,143, `pipeline/start.ts` 1,042, `state.ts` 409): the event matrix, admission, the daily pass with flood-resistant paging, deferred runs, gates-only refreshes, merging of cancelled runs, a global daily cap, and a rebuild of the run count from the Actions history when the bot comment's state is unusable.
- **Haskell** (`Trigger`, `Trigger.*`, `State`, `Job.Route`, `Job.Start`; about 2,200 lines): two pure decisions in one module, `Trigger.decide` for the router and `Trigger.redecide` for the start, which decides again on the issue as it is when the run begins. Three charged runs per issue per UTC day, and thirty reviews per UTC day on all issues (`Trigger.History`), counted from GitHub's list of the workflow's runs. The same list gives an issue's own count when the bot comment's state cannot be used. A run is refunded when its AI review did not happen through no fault of the team.
- **Extraneous, dropped:** deferred runs, gates-only refresh, merging cancelled runs but for a listed reviewer's waiting `/verify`.

**Quality.** The prototype states the same per-trigger rules three times (`decide`, `decideStart`, `route.fromPayload`) and repeats small helpers across files; a reviewer has to check that the copies agree. The Haskell version keeps both decisions side by side in one module with plain-English comments, and its tests cover the event matrix. Its daily pass and event parsing have run on GitHub's own events in a test repository. **Reviewability: Haskell clearly better; confidence: prototype better.**

### 2. Fund-side lists and the grantee set

**Required.** P: "Listed reviewers are SIG members and Canton Foundation or Digital Asset staff, on a list in the fund's repository"; tags come "from the tagging list in the fund's repository".

- **Prototype** (`people.ts` 428, `pipeline/grantees.ts` 431): YAML lists, fuzzy organisation matching, a roster parsed from a Markdown table, and a fourth grantee source: committers to a linked repository.
- **Haskell** (`People`, `People.*`, `Grantees`; about 900 lines): the lists, read from the default branch only; tagging patterns, compiled when the lists are loaded and refused if they do not compile; and three grantee sources. A listed reviewer or the milestone's champion can link with `/verify @login` any author who is neither a listed reviewer, the champion nor a grantee, and whose report on the issue the review would then read, or who posted a comment with a link or a picture there while the grantee set has no report.
- **Extraneous, dropped:** grantees by commit authorship. It defended against a case that a listed reviewer or the champion can settle with one command.

**Quality.** Both are straightforward. The Haskell module is small and its record parsers are explicit. **Reviewability: similar; Haskell slightly better.**

### 3. Gates

**Required.** P: "A gate script runs before the AI model sees anything. The committee edits the gate list by pull request. The first gates check the champion's endorsement, an open vote and unmerged dependencies. Gates report their result in the review and do not stop it."

- **Prototype** (`gates/*` 3,863, `spec/org-champion.ts` 638, `spec/field-text.ts` 535): the three gates and long explanatory notes. The champion field is read twice, once as Markdown and once as GitHub's rendered page, so that a different login cannot be smuggled into it.
- **Haskell** (`Gates`, `Gates.*`, `Champion`; about 2,100 lines): the same three gates from `config/gates.yml`. Review fixed the champion gate's rule order and two vote conditions that were listed in the config but never evaluated; an unknown condition now makes the gate "unknown".
- **Worth having, dropped:** the vote gate's timeline (an issue closed before its vote closed, and earlier rounds that did not pass). Only the prototype has it. This version leaves it out, as a review normally runs before its vote closes.

**Quality.** `gates/deps.ts` (1,575 lines) is the hardest file among the prototype's gates: it spends 300 lines modelling headings, tables and lists to decide what is "under" a merge line. The Haskell dependency gate is smaller, and GitHub has answered its query for open pull requests (`Gates.Facts.readOpenPulls`). The champion gate decides from the board as the writer reads it for the gates (`Board.GitHub`). GitHub has answered the two queries of that read for a test board and the token of a GitHub App, and `Board.GitHubSpec` reads the answers. **Reviewability: Haskell better. Correctness of its board read: shown on those answers only.**

### 4. Reading the approved proposal

**Required.** P: "it checks every acceptance criterion in the approved proposal against the delivered work."

- **Prototype** (six files of `spec/*`, about 2,300 lines, over a Markdown reader of its own of about 6,400 lines): finds the milestone's section in tracker headings, other headings or table rows; reads the criteria under labels, in plain lists and in tables; numbers them; and decides from scope phrases for whom each proposal-wide criterion is set ("each milestone", ranges, participles, prepositions).
- **Haskell** (24 modules of `Spec.*`, about 3,700 lines, over a Markdown layer of about 800 lines on `cmark-gfm`): the same rules, one for one, and eleven more. A section headed "Delivery and Acceptance" is read like one headed "Acceptance Criteria". Words over a list such as "A milestone is delivered when" set the list for every milestone, as "Each milestone is delivered when" does. When they end in a colon, they also hold for each list under them that has a label of its own, up to the next heading. A paragraph that starts with a sentence such as "The committee judges each milestone on the following." is set for every milestone too. A sentence that only says when milestones are paid, such as "M1 and M2 pay on delivery acceptance", is no criterion. A label or a heading of work done before the proposal closes a list of criteria and is no criterion, unless the label is an item of a list that a criteria label or heading opened. What the proposal puts under "Out of scope" or "Depends on" is no criterion either. An item of one short word, such as "SDK", is a criterion, but a number, a word for nothing and the name of a field, such as "Estimated Delivery", are none. In a table, the row's description, scope or details join its deliverable. Where the labels of a milestone name acceptance criteria and no deliverable, the lists under its other titles, such as "Contracts Library:", are its deliverables, but for those under a heading of amounts, risks or the like. In an issue body, which may be the delivery report, such a list is left out. What the proposal says of the milestone in paragraphs outside its lists is kept, to be shown as not judged. The structure of the text (list items, headings, rules, tables) is read from the tree that `cmark-gfm` produces, where the prototype finds it with patterns on raw lines.
- **Measured.** Every text that the prototype's tests and fixtures give to its reader was recorded, and the prototype's reading of each is the expected result of a test of this reader (`Spec.RealProposalsSpec`). There are 551 cases: 36 from real proposals and issue bodies, 392 milestones of short proposals, and 123 short issue bodies. 535 agree in every criterion's id, kind, line number and text. The 16 others are issue bodies with raw HTML, an image, an odd link, a broken table row or a deliverable of one short word, and one milestone whose list of work stands under another title. In 11 of them the bot follows what GitHub shows, in four it reads what the prototype passes over, and the last is a shortcoming of the bot (`docs/review-notes.md`).
- **How it got there.** The first Haskell reader was a simpler design, and differed on 18 of 36 real milestones and on 160 of the 515 short cases. It was replaced, not patched.
- **More places.** The Haskell reader finds a milestone in three places where the prototype does not look: a table that numbers its rows in a column headed `#`, a numbered list under words such as "the following four milestones:", and a quote, as in an amendment that quotes its proposal. Twelve milestones at the Fund stand only there. In a proposal with no heading below its title, it also takes the lines in bold for headings, and so finds the acceptance criteria of five of the twelve. Of an item in a numbered list it reads what is nested under it, and leaves out the words beside its title.
- **Not measured.** The loader around the reader, and the function that removes what a reader does not see.

**Quality.** The rules are now the same, apart from the eleven more above, so the two readers are about equally good, and equally brittle where they read English with patterns. The Haskell reader is not smaller than the prototype's rules. It is in more and smaller modules, each with its rule stated in a comment, and it relies on GitHub's own Markdown parser where the prototype relies on one written for it. The comparison also brought a defect to light: the first Haskell reader took minutes on some issue bodies of the size that GitHub allows. It now reads them in seconds. A change planned for after parity replaces the scope phrases with model calls that return structured output, which code then checks. **Reviewability: Haskell somewhat better, through `cmark-gfm` and smaller modules. Agreement: 535 of 551, the rest explained. Robustness of the wording rules: poor in both.**

### 5. Code checks

**Required.** P: "Scripts also check links, files, license, CI, package versions and whether the README's settings match the code."

- **Prototype** (`milestone/review/*` about 5,100 lines, `milestone/names.ts` 3,751, `refs.ts` 3,629): every check, plus per-language comment masking for the README-settings check (Ruby here-docs, PHP heredocs, Nix strings, `#if 0`), Git LFS and `export-ignore` reconciliation, and an HTML5 tokenizer to strip pages for REF-QUOTE.
- **Haskell** (`Checks.*`, `Job.Checks`; about 6,000 lines): links, files, license, CI, the package versions the report claims and the scoped npm versions the milestone promises, the settings the README and the report name and the names the delivered tests skip without (`Checks.Names`, `Checks.TestReads`), Scan facts, attestations, test-log traces, hidden text. Delivered repositories now count only links into code, never the Fund's own repository, and a repository outside the ecosystem's organizations only when the grant's organization owns it, a grantee or a repository the proposal names shares its owner, the report pins it to a version, or it is the only repository outside those organizations that the report links as code and either the report links files of it or the issue's title names it. When the grant's own organization is one of the ecosystem's and the report links no repository outside them, a repository of those organizations also counts when the report links files of it or pins it to a version. A single link to lines of a file is a quote: a repository whose code the report links in no other way counts only when a grantee or a repository the proposal names shares its owner, the proposal or the issue names it, or the grant's organization owns it. When no repository that the report links as code is the delivery, a link to a project's site on GitHub Pages stands for the repository that publishes it, if that repository is outside the ecosystem's organizations and its owner or the issue's title ties it to the grant.
- **Required:** AT-TRACE reads the posted log and, for a linked GitHub Actions run, the commit and result that GitHub records for it (REQ-4). The prototype reads the commit of such a run only beside a log that GitHub still keeps, and never its result. This version reads both. Here a log or a run at another version that the report names, such as an earlier release, neither passes nor fails, and a run in a repository whose delivered commit the bot guessed can pass but not fail.
- **Worth having:** the delivered commit must be shown to predate the report. Both versions check this; the Haskell version records the result in each claim's standing, which the verdict rules read directly.
- **Extraneous, dropped:** MS-DEADLINE, REF-QUOTE (covered by `URL_TEXT` claims, which code re-reads), RULES-STALE, the coverage report, the local Markdown report.

**Quality.** The prototype's checks are thorough, but `names.ts` and `refs.ts` are each larger than whole areas of the Haskell bot, and most of their code defends against contrived input. The Haskell checks are shorter, and pure wherever possible. `Checks.Delivered` (824 lines) is far over the 250-line target, and `Job.Checks` mixes orchestration with rule tables. Review found that when a group of checks threw an exception, its checks used to vanish; it now gives one unverified check. **Reviewability: Haskell much better. Coverage of unusual languages and repositories: prototype better.**

### 6. The evidence check

**Required.** P: "The delivery report should name the delivered version, give evidence for each acceptance criterion and include what reviewers usually ask for … If the evidence falls short, the bot posts what is missing and goes no further". "Measurement runs check every criterion even when the evidence check fails."

- **Prototype** (`evidence/*` 3,100, `criteria/evidence-checklist.json`): code decides every checklist item it can from 25 signal regex families and 17 conditions; one model pass maps items to evidence.
- **Haskell** (`Evidence.*` about 3,900 lines, `Agent.EvidencePass`): the same checklist file, and the prototype's signals split over six modules (`Evidence.Signals.Facts`, `Conditions`, `Live`, `Report`, `Assurances`, `Kinds`). Some now keep closer to the checklist's words than the prototype's (`docs/review-notes.md`). The evidence pass also looks once more at each ask that does not stop the review and that no code check settled, and drops one only by citing what shows that the report need not add it. The comment lists each dropped ask with one sentence on why and with those sources.
- Review found three defects introduced by the port: a pattern written with `"\b"` (a backspace character, not a word boundary) that never matched, a check that matched its pattern against the empty string, and a missed full commit hash at the end of a sentence. It also found that every tool of the evidence pass returned `null`, so the model could do nothing; the pass now uses the investigate pass's tools.

**Quality.** FTP's own triage calls the signal regexes "the least stable code in the repo", and that holds in Haskell too: they are tuned to reviewers' phrasing. They are the second target of the planned move to model calls. `Evidence.Artifacts` (626 lines) is the third largest Haskell module and needs splitting. **Reviewability: Haskell better. Robustness: poor in both. The evidence pass has run with the model only in dry runs, measurement runs and reviews in a test repository.**

### 7. Model passes and tools

**Required.** P: verdicts "met, partly met, not met or can't verify, with a one-line reason", heads-ups for quality calls, "Every fact behind a verdict or a heads-up has a location", "A second pass tries to disprove each verdict". "Each run has a time limit and a cost limit."

- **Prototype** (`agent/*` without `verify/`, 7,100 lines; `tools.ts` 2,912, `runs.ts` 1,393, `workspace.ts` 802): the turn loop, 13 run templates, HTML-to-text cleaning, workspace reads with LFS, symlink and submodule handling, `pr_state`.
- **Haskell** (`Agent.*` about 2,900 lines, `Workspace`, `Sandbox.Templates`): the same passes on one shared state, read-only tools, fifteen run templates, and no call to a model without a price. `read_page` opens only https addresses that the milestone, a delivered file or a page already read gives, and the pages and raw files of any repository on GitHub other than the Fund's and the bot's own. `list_changes` lists what changed in a delivered repository from one version to another. Every text the team controls reaches the model in a `<data>` block that it cannot close.
- **The loop** was read side by side with the prototype's before its first real call, and rewritten (`docs/review-notes.md`). It now does what the prototype's does: an answer goes back unchanged, the model thinks with an effort set for each pass, the conversation is cached, a turn's cost ceiling comes from the tokens the API counted, a request that could overflow the context window is not sent, and a cut-off answer, a paused turn, the tool-call cap and a finish beside a refused decision are each handled. Each pass writes a transcript. Two things the prototype has are still missing: its answers are streamed, and its credential comes from workload identity federation.
- **Worth having, dropped:** `pr_state` (a pull request's state at the cutoff). It always answered with an error in the port. The agent's tools can ask GitHub's API now, as `list_changes` does, so little code would bring it back.
- **Required:** the proposal says the bot "follows the team's build, test and demo steps". Both versions have templates for an example or binary of a Rust crate, an sbt task, a make target and a script of the repository, and this one also for the scripts of a Daml package on a Canton sandbox. The prototype held each requested run to a line of a file at the delivered commit that tells a reader to run it. This version holds a run with arguments to one line of a file, the report, another comment of the team's or the proposal, of which each argument must be a word, as must a name of its tool, for a shell script its path (lines that a backslash joins count as one, and a path in the folder of a Daml package names the folder), and checks that the script or the make target exists (`docs/extraneous.md`, entry 16). A run on LocalNet can give a project's own variables the values of `localnet.env`; it cannot set a variable to anything else.

**Quality.** Review found that the loop never counted tool calls, that the passes did not share one cost limit, and that `read_file` numbered lines from 1 instead of from the start of the range, so the model's citations would have been refused. The comparison with the prototype's loop then found that the first request with thinking would have been refused, and that a long pass would have stopped at its cost limit with most of the budget unspent. All of these are fixed and tested with a scripted model, and the passes have run with the real one in dry runs, measurement runs and reviews in a test repository, but the held-out evaluation has not scored the prompts yet. It is far easier to audit what the model can reach through the Haskell tools. **Reviewability: Haskell much better. Behaviour with a real model: not yet measured.**

### 8. Checking claims and verdicts

**Required.** P: "The posting job opens each location itself and drops any fact it cannot confirm. A met verdict needs at least one fact the bot read or ran itself, not only the team's own words."

- **Prototype** (`agent/verify/*` about 4,300 lines): per-type source reads, verdict and gap rules, verdict parts, an absence search with a per-language comment lexer, and a wording check with Unicode confusables and English grammar for "work"/"works".
- **Haskell** (`Verify.*` 1,900 lines, `Types.Claim`): each confirmed claim gets a source (`Independent`, `Harness`, `Grantee`, `Web`) and a standing (`Observed`, `Failed`, `Stated`, `Unverifiable`); the verdict rules look at standing, at whether a run could show anything of the delivery, at whether the review read a delivery report and, for a few rules, at the kind of a claim and the reason it gives. One verdict and one reason per criterion. The wording check is a list of words and phrases. It reads the sentence as a reader sees it (compatibility letters as plain ones, accents and invisible characters dropped) and refuses a sentence that still holds a letter outside ASCII, which covers every look-alike letter without a table of them.
- **Extraneous, dropped:** parts, gaps and overlaps; the mark on a claim that rests on code from before the grant, in place of which the model can list what changed since (`docs/extraneous.md`, entry 7); the grammar tables.

**Quality.** The standing model is the clearest improvement in the rewrite. The rule "Met needs something observed" is one pattern match that a reviewer can check, where the prototype spreads it across trust, time and baseline values. The wording check is far smaller than the prototype's and refuses fewer sentences: it has no grammar, so it catches a decision word only in the frames its list names. The absence search also has an undocumented blind spot (`TODO.md`). **Reviewability: Haskell much better.**

### 9. Posting and the writer

**Required.** P: "No job holds both model access and write access. A separate job without model access re-checks every cited source, then posts." "The posting job removes any link that is not a confirmed source and any tag of someone other than the milestone's champion or a person on the tagging list." "It tags at most three people."

- **Prototype** (`post/*` 4,100, `write/*` 1,500): a renderer that re-implements CommonMark entity and reference handling, a posting policy with its own Markdown scanner, and a writer that duplicates the state schema by hand so that it runs with no packages, from a sparse checkout of five files.
- **Haskell** (`Post.*` 2,050, `Write.*` 700): the renderer escapes every outside string with `plain` or shows it as code, and links only re-confirmed sources, what the gates read, the pages the code checks name, the line of the proposal where a criterion that the comment cuts starts, the lines of the report and of the proposal whose amounts of Canton Coin differ, the last comment that the grantee posted without a link or a picture when no delivery report was found, and the review's own run. `Post.Policy.linkProblems` parses the finished comment with `cmark-gfm` and fails the job if it finds any other link. The writer is a separate program; it checks each artifact's digest, and checks the comment again with its own mention reader.
- **The writer's build.** The writer and the modules it imports are a package of their own (`writer/`, 21 modules, 3,500 lines), and the jobs that hold the App's token build only that (`nix build .#writer`). It depends on 15 packages (`aeson`, `http-client` and the like) and on none of the bot's readers of Markdown, YAML, archives or tokens. The prototype's writer had no dependencies at all, which a Haskell program cannot match.

**Quality.** Review found that the Haskell verify job wrote the comment without its marker and state line, so every comment would have been refused. It also found that the renderer and the link filter disagreed about what counts as a link; the filter was replaced by a parse of the finished comment. This is now the best-reviewed area of the Haskell bot. **Reviewability: Haskell better. Supply-chain exposure of the writer: prototype better, by 15 pinned packages.**

### 10. The board

**Required.** P: "On project boards the bot changes only the Status field of the Dev Fund Milestones board." "It never moves a milestone into Ready for Vote or a later column."

- **Prototype** (`board.ts` 445) and **Haskell** (`Board` 145, `Board.GitHub` and `Board.GitHub.Answers` 420): the same rules. One constant mutation; names resolved on every run; writes only from allowed columns; no write after a person's later move unless the report has changed; the Status read back after writing.

**Quality.** The Haskell split puts the decision (`Board.decideStatus`) in a pure module of 145 lines that a reviewer can read in one sitting. Its GraphQL has read and set the Status on a test board, with the token of a GitHub App. **Reviewability: Haskell better.**

### 11. The test environment

**Required.** P: "each run gets a fresh Nix-built Docker container, isolated under gVisor and deleted afterward. It holds no keys, has no route to any other network, and reaches only approved package sources. Each run has a time limit and a cost limit." "Steps that need a node run there against a LocalNet with test parties." Milestone 1: "At least 3 of the milestones from other grants need a LocalNet, and the bot runs their LocalNet steps itself."

- **Prototype** (`milestone/sandbox/*` about 6,800, `localnet/*` 2,100): planners for Node, Rust, Go, Python, Daml and the JVM; a session with adversarial log reading and CPU polling; test counts for nine runners; LocalNet start, attach, isolation, probe, provisioning and forwarders. Measured on FTP's host.
- **Haskell** (`Sandbox.*` 8,800): planners rewritten to return command lists, which one module assembles, and one more, for Cabal; TOML and YAML parsed with libraries; no commands in the plan sent to the host; only gVisor runtimes accepted; logs cut while they are written; refused proxy hosts named when a fetch fails. Review fixed a long list of planner defects: phase 2 never entered the source folder, held files were never moved aside, the Daml SDK was never set up, and Gradle and sbt were never told about the proxy. It also found that `build.sbt` was never read, so no sbt project got a run.
- **Measured:** the reader of test counts was compared with the prototype's on the 330 logs that the prototype's tests give it. It agreed on 173: it read nothing from vitest, node:test, mocha or sbt. It was replaced by a port of the prototype's rules and now agrees on all 330 (`docs/review-notes.md`). The planners, and the part that decides what a failed log means, have not been compared.
- **Required:** LocalNet. A run that needs a node joins a second internal network with only LocalNet's canton, splice and nginx containers. A probe under gVisor must show that Postgres, the host and the internet cannot be reached from it, and provisioning must report the test parties, before any run on it starts (`Sandbox.Localnet.Attach`, `Sandbox.Localnet.Provision`). The prototype's version of this ran on FTP's host; this one has run with LocalNet 0.9.3 on a test machine and on Obsidian's test host, for one project written in Rust.
- **Worth having, missing:** reading back the settings of LocalNet's own containers; the Canton version in `localnet.env`. Provisioning uploads the licensing package of cn-quickstart, whose contracts the tests of an SDK create, and no other DAR, by choice: the project's own test or script uploads the DARs it needs, with the admin token (`sandbox/README.md`).
- **Extraneous, dropped:** the giant refused-variable table, the hand-built X.509 encoder, the YAML-subset checker on the host.

**Quality.** The Haskell planner is much easier to review: each language's plan is a small pure function, and the commands are tested as text. Plans for every language have run in containers on a test machine, and for every one but Haskell on Obsidian's test host, but the number of defects review found in the port suggests that more remain. The prototype's 2,179-line `output.ts` is over-built, but it encodes runner quirks learned from real logs; the one part of it compared so far showed the bot wrong on almost half the cases. **Reviewability: Haskell much better. Readiness: prototype well ahead.**

### 12. The test host

**Required in effect.** P: "Obsidian hosts the test environment."

- **Prototype** (`host/*` 2,200, `setup.sh`, `cleanup.sh`, `reap.sh`, systemd units): the service, OIDC with its own token check over `node:crypto` (240 lines), signing, a re-plan and comparison of every command, and a check that the host's checkout is clean and at the pinned commit. The scripts ran on a real host.
- **Haskell** (`Host.*` 3,650, including `Host.Admin.*`): the service, OIDC with the plan's digest in the audience, Ed25519 signing with the key parsed at start, and the admin scripts translated to Haskell with tested pure parts (firewall rules, `iptables` parsing, slice limits). The token is checked by the `jose` library. The check it replaced was written for this program and read a token's expiry from the wrong starting date, so it would have refused every real token (`docs/review-notes.md`). The queue of plans is kept in a file and survives a restart. The host takes only a plan made by the commit it was built from; it is a Nix build, so there is no checkout to keep clean.
- **Worth having, missing:** nothing that the prototype's host had, apart from what `docs/extraneous.md` drops.

**Quality.** Translating the admin scripts into Haskell makes their logic testable, but an operator now has to read Haskell where a shell script would do, and of its LocalNet commands `localnet pin` has run only on a test machine and `localnet open` only on Obsidian's test host. `Daemon.editDaemonJson`, `Disk` and `Iptables.inputDrop` need the most careful reading. **Reviewability: mixed. Readiness: prototype ahead.**

### 13. Evaluation and measurement

**Required.** P: "hold out 20 past milestones at random … by a method published at grant start", "Later updates … never use the held-out 20", "the bot sees the issue only up to the team's delivery comment", "It reruns on every change to the bot's instructions or model", and the Milestone 1 measurement on "this milestone's own delivery and on at least 10 milestones from other grants outside the held-out 20", at least 3 with a LocalNet, with the grader's verdict recorded first.

- **Prototype** (`eval/*` 8,700): frame, ledger, draw, beacon with a full BLS12-381 pairing, runner, grader sheets, scorer, guard with file-name folding for macOS and Windows, and an importer of Actions run artifacts with signature and digest checks. The scorer checks the measurement's composition.
- **Haskell** (`Eval.*` 3,400, `AsOf`): frame, ledger, draw, beacon checked by two relays and `randomness = sha256(signature)`, runner, sheets with blind and reveal hashes, scorer, guard and tolerance gate in CI. Review fixed the sent-back confidence comparison and joined words on the grader's sheets.
- **Required:** the composition check (REQ-2). `Eval.Composition` says whether the scored milestones include this grant's own delivery, at least ten milestones of other grants that are neither held out nor the teams', each counted once and from a run that names its starter and that no staff of either team started, and at least three of those with a LocalNet run, and it lists milestones with no second sheet. The prototype had the grader record whether LocalNet steps were needed and run; this version reads that from the run folder.
- **Required:** under a cutoff, both versions read the issue's title, body and comments as they were then, and leave out what cannot be read at that time (`Dfreview.AsOf`). The Haskell version also leaves out the package versions and releases published after the cutoff, and the issues and pull requests of other repositories opened after it.
- **Worth having, dropped:** the BLS check, and importing runs from Actions artifacts, which proves that a measured run happened in the Fund's workflows. The Milestone 1 measurement does not need the import, because the grader, or someone outside both teams whom the grader names, starts the runs on other grants' milestones (`eval/METHOD.md`).
- **Extraneous, dropped:** file-name folding, and most of the guard's Git plumbing.

**Quality.** FTP's triage rated about 12% of `guard.ts` and 25% of `import-run.ts` as essential. The Haskell modules are a fraction of the prototype's size and readable. **Reviewability: Haskell much better. Provenance of measured runs: prototype better.**

### 14. Marks

**Required.** P: "Anyone can mark a wrong verdict or finding with a command in the issue, and the teams answer every mark. Marks by listed reviewers count toward Milestone 3."

- **Prototype** (`stats.ts` 1,604): mark parsing, Milestone 3 counting, cost tables, a calibration export, a renderer.
- **Haskell** (`Marks` 234, `Marks.Issue` 141, `MonthlyTotals` 113): mark parsing, counting with the exclusions the proposal sets, and acknowledgement by reaction. `dfreview marks` prints the counts and lists each mark with who made it and the line it names; with `--jsonl` it prints the marks in the prototype's `marks.jsonl` format. `dfreview costs` holds each month to its limits, for the re-scope rule (P: "Builds or monthly runs above the limits … trigger a re-scope").
- **Worth having, missing:** the fields of the `marks.jsonl` export that this version has no value for, and the prototype's check that the model's prices are still the ones its cost limit was set at. A change of price triggers a re-scope too (P: "So does a change in the model provider's price or terms"), so a person compares the prices each month (`docs/deploy.md`).

**Quality.** Small and clear. **Reviewability: Haskell better.**

### 15. Workflows and credentials

**Required.** P: "Its token can read the fund's repository, post issue comments and update project boards … It holds no other permission." "No job holds both model access and write access."

- Both keep `permissions: {}` at the top, digests on every artifact, and the App key and model access in separate environments (`docs/threat-model.md`).
- **Worth having, weaker in Haskell:** the model key is a stored secret; the prototype used workload identity federation. Every job that runs the bot's code builds it with Nix, and without a binary cache a review with the model off took 40 minutes, nearly all of it building, though the tests of each build were left out.

**Quality.** The Haskell workflow templates are shorter because the logic moved into `dfreview`, and every job that runs the bot's code builds it at the same pinned commit. They rely on YAML anchors. Both workflows have run in a test repository, with the model off and on. `actionlint` reads them without an error, every command line in them names a subcommand and options the programs have, and the GraphQL texts of the bot are valid against GitHub's published schema (`docs/review-notes.md`). **Reviewability: Haskell better. Neither version's workflows have run in the Fund's repository.**

## What the rewrite is for, and what it costs

The rewrite delivers what its design aimed at: code that a reviewer can read. Most areas that were 3,000 to 25,000 lines in the prototype are 500 to 3,900 lines here. Most of the saving comes from using `cmark-gfm` instead of a hand-written parser, dropping defences against contrived input, and turning the verdict rules into a small typed model. The reader of proposals is an exception: its rules were carried over one for one and take more lines than the prototype's. Most of what the proposal requires is present.

The cost is confidence. The prototype's defences were often excessive, but many were learned from real data, and its test suite is more than six times larger. The Haskell code was first written by fast models, and hand review then found a serious defect in nearly every part it read. Several would have stopped the bot from working at all: the comment without its marker, the evidence pass with no working tools, and the sandbox job that ran nothing. Parts that have not yet had the same line-by-line reading deserve the same caution.

Reading a part side by side with the prototype's has found such defects each time it was done. The reader of proposals differed on 160 of 515 recorded cases and was rewritten. The reader of test counts differed on 157 of 330 recorded logs and was rewritten. The model loop would have had its first request with thinking refused. The test host's token check read a token's expiry from the wrong starting date, so it would have refused every real token. The parts that have had this comparison are those four, the wording check and the reading of event payloads. Of the code checks, the evidence signals and the gates, only the results of dry runs on twelve past milestones have been compared (`docs/review-notes.md`). The planners of the test environment and the tools the model calls have had neither comparison. These five are where the prototype most likely still knows something this version does not (`docs/parity-plan.md`, Phase E).

The required pieces are now written: the LocalNet wiring, the runs for demo steps, the measurement's composition check, the issue as it was under a cutoff, and a reader of proposals that agrees with the prototype's reader on every recorded case but sixteen. The Haskell bot has run with an App token and through its events workflow in a test repository, and with a LocalNet on a test machine and on Obsidian's test host. Before Milestone 1 can be claimed, it still needs its first runs in the Fund's repository, a reviewer's word in the issue on what a report on another team's milestone got right and wrong, the Security SIG's review of the workflow (`docs/threat-model.md`) and the measurement that `eval/GRADER.md` describes.
