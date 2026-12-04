# Held-out eval: method

Status: current. Last revised on 23 November 2026. Proposed to the committee.

This is the method the spec asks to publish at grant start (P:46). The spec is this grant's proposal on the Fund's repository, [`rfps/governance-identity-network-coordination/2026-10-FTP-dev-fund-reviewer.md`](https://github.com/canton-foundation/canton-dev-fund/blob/2639ed4bf19bb6e609ded5e6d6a473b2c2272258/rfps/governance-identity-network-coordination/2026-10-FTP-dev-fund-reviewer.md) at commit `2639ed4b`, the head of PR #912; P:n is line n of that file. It says which past milestones may be held out, how 20 of them are drawn, what the bot sees of each, how the 20 stay out of the bot's notes, checklist and prompts, and how a run is graded and scored. All counts are from the snapshot of 2026-10-28. Sections 3 (committee work), 4 (the weights of the strata), 5, 7 (pages read on the day of the run) and 8 (who keeps the sheets and the per-issue results) hold decisions for the teams.

Files:

| File | What it holds |
|---|---|
| `eval/labels.json` | The frame: every closed issue of 2026-10-28 with its kind, label, confidence, first delivery comment and exclusion reasons |
| `eval/frame.ts` | The frame rebuilt for the freeze's cut-off (section 6, steps 1 to 3): every issue decided by then, with its kind, milestone key and first delivery comment. It sets no label: an issue already in the frame keeps its own. It prints ids, times and logins, never a word of a comment |
| `eval/exclusions.json` | The exclusion ledger: each category with its reason and source |
| `eval/ledger.ts` | The ledger's rule for a run of the bot started by hand, such as `dfreview review <n> --dry-run`: the check before the run starts, and the run's entry in `development` (sections 3 and 8) |
| `eval/sample.ts` | The draw. `node eval/sample.ts` prints the pool and the sizes, and `--seed <seed>` a draw; `--help` lists the options that sections 6 and 9 use |
| `eval/beacon.ts` | The seed: a round of the drand beacon from two relays that must agree, with its BLS signature checked against the chain's public key in code that needs no dependency. `node eval/sample.ts --beacon <round>` runs it |
| `eval/scan.ts` | The scanner of issue numbers in the repository, and the guard for the held-out 20 |
| `eval/run.ts` | The runner: each milestone of a list in measure mode, as of its cutoff. A run of the held-out 20 is sealed |
| `eval/import-run.ts` | The Milestone 1 measurement: the Fund's own measure-mode runs of its review workflow, taken in from GitHub with each artifact checked against GitHub's digest, as results that `eval/grade-sheet.ts` and `eval/score.ts` grade and score (section 8) |
| `eval/grade-sheet.ts` | The grader's sheets: step 1, blind, and step 2, the bot's lines to judge |
| `eval/score.ts` | The scorer: agreement per criterion, the catch share and the Milestone 1 grader score |
| `eval/guard.ts` | The eval gate that CI runs: the tolerance gate, the held-out guard, the score requirement, and the checks of sections 3 and 6 on the draw, the frame, the ledger and file names |
| `eval/baseline.json` | The baseline: the score each later run of the held-out 20 is held to; null until the first graded run |

## 1. Pool

The frame is every issue of `canton-foundation/canton-dev-fund` decided by the freeze (section 6): closed, or open past its acceptance point (section 5, option b). On 2026-10-28 it holds the 125 closed issues.

Each issue has a kind:

| Kind | Closed on 2026-10-28 | In the pool |
|---|---|---|
| `project`: a milestone of a project grant | 85 | yes |
| `da-187-monthly`: a monthly report of PR #187's Milestone 1 | 6 | yes |
| `da-maintenance`: a monthly maintenance report of PRs #47 to #50 | 32 | no |
| `not-a-milestone`: a SIG change, a scope amendment | 2 | no |

Digital Asset's monthly maintenance reports are excluded, not a stratum of their own. The bot never reviews them unasked: their titles name no milestone and they carry no `milestone-tracking` label, so the rule in [docs/design-m1.md §5](../docs/design-m1.md#5-triggers-and-the-run-limit) does not select them. Only a listed reviewer starts a review of one, with `/verify`, the start label or a manual run (`startable()` in `src/trigger.ts`). The spec's own count leaves them out too (P:103). They are voted per quarter, and all 32 were accepted, so their label carries no signal about a review. The monthly reports of PR #187's Milestone 1 are milestones under that rule and stay in the pool, but that milestone is used by the notes, so the same-milestone rule (section 3) excludes all of them.

An issue enters the pool only with a delivery comment. It is the first comment that `deliveryComments()` in `src/milestone/review/report.ts` returns. `eval/labels.json` stores its id, time and author, the number of comments before it (`earlier`) and how many of those its author wrote (`earlierByAuthor`), whether it was edited after it was posted (`editedAfterT`), and whether it was edited after the first reply by someone else (`editedAfterReply`). On 2026-10-28, 109 of the 125 closed issues have one. An issue whose report is only in the issue body, or on another page, has no delivery comment and is refused.

## 2. Labels and strata

The two strata are the board research's labels (2026-10-28). The rule:

- **Acceptance point A** is the earliest of: the GitVote "Vote closed ... passed" comment; a staff comment that declares the threshold reached; the staff request for the payment party ID after a passing vote check; the "Paid via" comment. Without one, the milestone was not accepted.
- **Sent back** means that before A (or before closing, if never accepted) a reviewer did one of these, and the team answered with a change (a new link, release, doc, edit or fix), or the milestone was never accepted:
  - R1: said a deliverable, criterion or piece of evidence is missing, not met, inaccessible, broken, private, dead-linked, not merged or not verifiable, and asked for a fix;
  - R2: paused, held, cancelled or withheld the vote, or voted against with a reason about the delivery;
  - R3: moved the item to Ready for evidence, or closed it pending an amendment.

  A reviewer is Foundation staff, a Tech & Ops voting member or alternate, the champion, or a Digital Asset engineer or Security SIG member reviewing the milestone.
- **Accepted** is everything else: questions answered from the report, suggestions for later milestones, payment and split talk, waivers, votes that failed only on turnout, comments by non-reviewers.
- **High confidence**, sent back: an explicit request, and acceptance came only after the fix, or never. **Medium**: the fix or answer came while the vote went ahead.
- **High confidence**, accepted: the reviewers accepted the delivery as it stood. **Medium**: the acceptance was borderline. A criterion was waived, or accepted though not met as worded; only part was approved (one tranche, one quarter); gaps or clean-ups were deferred to later milestones; a recommendation came after the vote; or a sign-off names a fix whose request is not in the thread.

Labels use only comments after the delivery comment. Only high-confidence labels are drawn. Section 5, step 5, may admit medium sent-back labels; medium accepted labels are never drawn. On 2026-10-28 the in-scope issues hold 16 high and 6 medium sent-back labels, and 55 high and 9 medium accepted labels. Five closed milestones are in neither stratum: they closed without a delivery or an acceptance.

## 3. Exclusions

An issue in any category of `eval/exclusions.json` is never drawn. The ledger only grows: an issue stays excluded after its citation is deleted or its use ends, because what was learned from it stays in the bot.

| Category | What it excludes | Source | Labeled in-scope issues hit |
|---|---|---|---|
| `team` | Milestones of FTP's grants (PR #78: #468 to #471; PR #617: #939, #940) and Obsidian's (PR #32: #199 to #202; PR #107, with Digital Asset: #239 to #242 and tracker copies; PR #269: #537; PR #459: #772 to #775; PR #533: #842 to #849 and tracker copies). This grant's milestones are added when staff open them. | proposal files mapped to issue titles | 8 |
| `teamAffiliated` | Milestones where a team member is named as a user, design partner or champion, or posted user feedback: FTP on #221, #274 and #386 to #389; Obsidian on #313; Obsidian as a design partner of Hacken's grant (PR #302); an FTP team member as the champion of the C# / .NET SDK grant (PR #46) | FTP's draft list (Sources, below); `docs/history/backtest.md:29`; Hacken's proposal file; PR #46's assignees | 7 |
| `playbook` | The 35 issues the playbook was written from | `knowledge/README.md:22` | 35 |
| `precision` | The 8 issues of the precision measurement; the tool was fixed for what it found | `docs/history/precision.md:3` | 8 |
| `backtest` | The 12 issues of the backtest | `docs/history/backtest.md:3` | 12 |
| `repoCited` | Every number the scanner finds in the repository outside `eval/` | `node eval/scan.ts` | 48 |
| `development` | Threads read while building or measuring the bot | research notes of 2026-10-28 (Sources, below); then the `by` of each later entry | 58 |
| `measurement` | The LocalNet candidates for the Milestone 1 measurement, which must stay outside the held-out 20 (P:64) | LocalNet research of 2026-10-28 (Sources, below) | 18 |
| `sameMilestone` | Other issues of a milestone that is excluded for a use: monthly reports, tranches, tracker copies | milestone key from the titles | 3 |
| `outOfScope` | The kinds outside the pool (section 1) | board research (Sources, below) | 0 |

Issues can carry several reasons; the last column counts each category on its own.

**What counts as a use.** An issue is used when someone reads its comments after the delivery comment, or runs the bot on it, while writing or tuning the bot's notes, checklist, prompts, gates, criteria, limits or code. Citing it anywhere in the repository outside `eval/` is a use, and so is using it in a measurement. These are not uses: reading titles, labels, dates, the board Status and other metadata; counting; and labeling for `eval/labels.json` by someone who writes nothing outside `eval/`. Counting fetches comments and only counts them: the prototype's HTTP cache shows that on 2026-10-16 the comments of nearly every milestone issue were fetched, as `node src/stats.ts --deliveries` does to count delivery reports per month.

**The development seed.** On 2026-10-28 the ledger records the threads that the notes under Sources (below) say were read. The evidence checklist research read all 35 playbook issues in full. The LocalNet research read the delivery reports and some reviews of its candidates, and checked #288, #289, #850 and #865. The gates research read 34 milestone issues in full, and the champion comments on #552, #553, #555, #814, #823 and #882. The runtime research and the gap analysis quoted comments on #280, #286, #817 and #874. The prototype's code checks ran on #221, #468 and #554 on 2026-10-14; their output is in the teams' notes, not in this repository. The board research read every timeline to label it. That is labeling, and its note is the label source. Its section 4 quotes the signal of every sent-back case, so no change that writes the bot's notes, checklist, prompts or gates may use that section.

**Same milestone.** Monthly reports, tranches (1/2 and 2/2) and tracker copies of one milestone share a key (`<proposal PR>/<milestone>`, in `eval/labels.json`). When one of them is excluded for a use, the others are excluded too: the bot has seen that milestone. `eval/sample.ts` also applies this rule within the frame on its own, so a new ledger entry carries over to the issue's twins.

**Committee work by a team member.** A voting member of the Tech & Ops Committee from one of the two teams (the proposal discloses this) keeps voting on other teams' milestones (P:117), and so reads their threads while the frame grows. The method has to say how that counts. Two questions for the teams, with the counts of 2026-10-28 (comment authors and times only):

- *Are milestones on which a team member commented as a reviewer excluded?* That member commented after the delivery comment on the one eligible high-confidence sent-back milestone, whose sent-back signal is that comment, and on 3 of the 15 eligible accepted ones. Excluding them would leave 0 high-confidence sent-back and 12 accepted milestones. Of the in-scope milestones closed from July to October 2026, the member commented after the delivery comment on 5 of 13 high-confidence sent-back and 14 of 43 high-confidence accepted ones. The exclusion would cut option (d)'s growth (section 5) from about 3 to about 2 eligible sent-back milestones a month, and from about 8 to about 5.5 accepted ones. Reaching 5 eligible sent-back milestones would then take about 12 weeks, past the 60-day limit of section 5, step 4.
- *Are that member's reads as a voter during the wait uses?* Under the rule below, each would be logged in `development` and exclude the milestone, and a voting member may read every milestone put to a vote.

**Proposed:** neither is excluded. Reading and commenting as a committee member is not a use, on two conditions: until the freeze, that team member writes nothing in `knowledge/`, `criteria/`, `prompts/`, `config/`, `calibration/` or the gates and labels nothing; from the freeze on, section 8 binds them like everyone else. The eval reports the held-out milestones on which a team member commented after the delivery comment apart, as well as with the rest. The ledger's `development` category records this rule. With this choice, the estimate of option (d) in section 5 stands.

**Adding to the ledger.** From 2026-10-28 until the freeze, nobody on either team reads the comments of a milestone outside the ledger, and the bot does not run on a past milestone outside it. Committee work, as above, is the one exception that is not logged. Each other exception is logged the same day:

1. Append `{"issue": <n>, "date": "<YYYY-MM-DD>", "by": "<who or what read or ran it>", "what": "<what was read or run>"}` to `categories.development.entries`. A run of the bot started by hand writes its own entry before it starts (`eval/ledger.ts`). Measurement picks go into `measurement.issues`.
2. After citing an issue anywhere outside `eval/`, run `node eval/scan.ts --update eval/exclusions.json`.
3. Run `node eval/sample.ts --sync`, which rewrites the `excluded` lists in `eval/labels.json`, then `node --test test/eval/eval-sample.test.ts`. A test fails while any number the repository cites is missing from the ledger. The draw, `--sync` and the tests refuse a ledger with a number that is not an integer, an `issues` that is not an array, or an entry field other than those above (`issue`, `issues`, `date`, `by`, `what`, and `team`, `why`, `source`, `milestone`, `via` in the other categories), so a mistyped entry cannot leave its issue drawable.

**Sources.** The teams hold the notes and the script the ledger cites; they are not in this repository.

- Board research of 2026-10-28 (board.md): the labels of section 2, the team milestones and the kinds outside the pool.
- Evidence checklist research of 2026-10-28 (checklist.md): `development` entries.
- Gates research of 2026-10-28 (gates.md): `development` entries.
- Runtime research of 2026-10-28 (runtime.md): `development` entries.
- Gap analysis of 2026-10-28 (gaps.md): `development` entries.
- LocalNet research of 2026-10-28 (localnet.md): `development` entries and the candidates in `measurement`.
- FTP's draft list of the milestones on which FTP is named as a user or posted user feedback: `teamAffiliated` entries.
- The development runner, a script that runs the whole review chain with the model: the `development` entries logged under its name (`DEV_RUNNER` in `eval/ledger.ts`), among them the dev reviews of `test/fixtures/dev-runs/`.

## 4. Sizes

The held-out set has 20 issues. The sent-back stratum takes every eligible sent-back issue up to 10. The accepted stratum takes the rest. When the pool cannot fill 20, or holds no eligible sent-back issue, the draw stops with an error and draws nothing: without a sent-back milestone the eval has no catch share (`sentBackMin` in `eval/sample.ts`, 1; the freeze pull request may raise it before the seed exists).

Ten is half the set, not the population share. The catch share is computed on the sent-back stratum alone. With 10 cases a change of 2 caught milestones, the tolerance in [docs/design-m1.md §12](../docs/design-m1.md#12-measurement), is 20 points; at the population share, about 30% of decided project milestones (21 of 70 from July to October 2026), the stratum would hold 6.

Because the sent-back stratum is over-sampled, the eval reports agreement per criterion for each stratum, and an overall figure that weights each stratum by its share of the eligible frame at the freeze.

**Weights (decision for the teams, before the first baseline).** The weights are issue counts: each stratum's agreement is weighted by the number of its eligible issues at the freeze, the length of its order in `eval/heldout.json` (`overallRate()` in `eval/score.ts`). That is the default. The other choice is the combined ratio estimator, which weighs each stratum's agreement by its eligible issues times the mean number of criteria of its held-out milestones (N_h × m̄_h). The overall figure is then an estimate of the share of all the eligible milestones' criteria on which the bot agrees; with issue counts, each stratum weighs as much as its milestones, whatever their number of criteria. The two differ when the milestones of one stratum have more criteria than those of the other. The choice is made before the first baseline, since a score weighted otherwise than the baseline does not compare with it (`toleranceGate()` in `eval/guard.ts`).

## 5. The sent-back problem (decision for the teams)

On 2026-10-28, after every exclusion:

| | Sent back, high | Sent back, medium | Accepted, high |
|---|---|---|---|
| Closed, in scope, labeled | 16 | 6 | 55 |
| Not excluded | 1 (#250) | 1 (#248) | 16 |
| With a delivery comment | 1 | 1 | 15 (#285 has none) |

The pool holds 16 drawable high-confidence issues: 1 sent-back and 15 accepted. It cannot fill 20 even with every sent-back issue held out.

Where the 16 high-confidence sent-back milestones went: 3 are the teams' own (#200, #468, #469); 9 more are in the playbook (#286, #287, #312, #388, #446, #478, #529, #770, #789); #311 is in the precision measurement; #387 and #389 carry FTP's user feedback and are LocalNet candidates; #250 is left. Of the 6 medium ones, #248 is left.

Options:

- **(a) Hold out every eligible sent-back milestone and fill with accepted ones.** On 2026-10-28 that is 1 + 15 = 16, four short of 20, and the catch share would rest on one milestone. With medium labels, 17.
- **(b) Also admit open milestones once their review cycle has ended.** Of the 7 open milestones already sent back, 5 are excluded (#447, #666, #808, #817 and #887: LocalNet candidates or read in full by the gates research). #249 and #314 remain and add up to 2 when their cycles end. Of the 4 open milestones past their acceptance point (#282, #666, #808, #814), only #282 is not excluded. With (a): at most 3 sent-back and 16 accepted from the snapshot of 2026-10-28.
- **(c) Rebuild the playbook from fewer issues.** Of the 12 sent-back playbook milestones outside both teams, 7 are also used elsewhere (backtest, gates research, FTP's feedback, the process note), #529 and #770 have no delivery comment, and #220 and #546 are medium. That leaves #287. Freeing it means dropping it from the playbook and from the new evidence checklist, which were both written by people who read its whole thread. It would no longer be held out in substance.
- **(d) Freeze later.** Each milestone decided between 2026-10-28 and the freeze enters the frame unless someone uses it. From July to October 2026 about 17 project milestones were decided a month, about 5 of them sent back. With 73% of sent-back labels at high confidence, and assuming about a fifth of new milestones are lost to team milestones and measurement picks, that adds about 3 eligible sent-back and 8 eligible accepted milestones a month.

**Proposed: (d) with (a) and (b).**

1. Draw at the freeze after approval, not on the snapshot of 2026-10-28.
2. The frame holds every in-scope milestone decided by the freeze: closed, or open past its acceptance point (`"closed": null`).
3. Until the freeze, the rule in section 3 protects new milestones: no reads outside the ledger, no bot runs on past milestones outside it.
4. Merge the freeze pull request once the frame holds at least 5 eligible high-confidence sent-back milestones and enough accepted ones to reach 20, and no later than 60 days after approval. At the July to October rate, 5 is reached about 6 weeks after 2026-10-28, sooner if #249 and #314 close.
5. If the frame still holds fewer than 5 at day 60, the freeze pull request says, before the seed exists, whether medium-confidence sent-back labels join the sent-back stratum (`minConfidence['sent-back']` in `eval/sample.ts`; the accepted stratum stays high-only). The eval then gives the catch share as "k of n".
6. Do not take option (c).

The teams also decide who labels the milestones decided after 2026-10-28. Proposed: a person outside both teams, or a labeling run that writes only `eval/labels.json`.

**Core-team deliveries.** 12 of the 15 accepted milestones eligible on 2026-10-28 are Digital Asset's. The checklist research found that reviewers let gaps pass on core-team deliveries, so on these the bot will raise gaps that the reviewers did not.

**A committee member's review.** #250's sent-back signal is a review comment by a voting member of the Tech & Ops Committee from one of the two teams (the proposal discloses this). If milestones where a team member reviewed as a committee member are excluded too (section 3, committee work), no high-confidence sent-back milestone is left on 2026-10-28, and 12 accepted ones are.

## 6. Freeze, seed and draw

**Freeze.** A pull request in the bot repository rebuilds `eval/labels.json` and `eval/exclusions.json` for the cut-off and pastes the output of `node eval/sample.ts` into its description. To rebuild the frame:

1. List every issue (`GET repos/canton-foundation/canton-dev-fund/issues?state=all`) and keep those decided by the cut-off.
2. Set the kind (section 1) and the milestone key from the title.
3. For each, run `deliveryComments()` on the comments and keep the first. Store its id, time and author, `earlier` and `earlierByAuthor`, `editedAfterT` when its `updated_at` is later than its `created_at`, and `editedAfterReply` when its `updated_at` is later than the next comment by someone else.
4. Label the milestones that have no label (section 2).
5. Update the ledger (section 3): the scanner, the measurement picks, the development entries, the same-milestone entries for new twins. Then `node eval/sample.ts --sync`.

`node eval/frame.ts --cutoff <time> --out eval/labels.json` does steps 1 to 3, and `--open <n,n,...>` adds the open milestones past their acceptance point with `"closed": null`. It prints ids, times and logins, never a word of a comment. `node eval/sample.ts --freeze-check --approved <day or time>` says whether the freeze pull request merges (exit 0) or waits (exit 1) under section 5, steps 4 and 5. `--at <day or time>` makes that check for another time than the current one. A day is YYYY-MM-DD in UTC, and a time is ISO 8601 with `Z` or an offset.

A reviewer from outside both teams (a committee member or a Foundation reviewer) approves the freeze pull request. Its merge time `M` is the `merged_at` of the pull request.

**Freeze rules.** The base branch, here and in section 8, is main: CI holds a pull request to main's baseline, draw, frame and ledger, whatever branch it is based on (`.github/workflows/ci.yml`).

1. Only the first freeze counts.
2. Issues drawn once stay held out for good: a later version of the eval may add issues, never remove one.
3. Once the base branch holds `eval/heldout.json`, the eval gate in CI fails a pull request that deletes it or drops or changes anything it holds: a pull request may add a new key, or a new item at the end of a list (section 8).
4. The gate fails a pull request that leaves an `eval/heldout.json` that the guard or `eval/run.ts` cannot read, the pull request that adds the draw included, since no later pull request could repair it.
5. An issue's cutoff moves once, by one entry of `cutoffs` (Replacement, below): `eval/run.ts` runs an issue at the last entry that names it, so the gate fails a pull request that adds an entry for an issue an earlier entry names.
6. Until such an entry, an issue's cutoff is the delivery comment that `eval/labels.json` gives it at the freeze.
7. Once the base branch holds the draw, the gate fails a pull request whose frame gives a held-out issue another delivery comment than the base branch's frame gives it, none included, or another time for that comment, since `eval/run.ts` reads both.
8. A held-out issue that the base branch's frame gives no delivery comment gets its cutoff only by a first entry of `cutoffs`.
9. From the freeze to the draw's merge nothing is held out on the base branch, so only review keeps a pull request from changing the delivery comment of an issue the draw then holds out.
10. The gate fails a pull request that adds or changes a path that lies in `eval/` on macOS or Windows, or takes its place there, but is not in `eval/` as git writes it: `EVAL/heldout.json`, a link `EVAL`, or a link `eval`, which takes the place of `eval/` everywhere.
11. It fails one that adds or changes a path in `eval/` that is not ASCII, that is the same file on those systems as another path of `eval/` or a file the eval reads by name, or that lies in a folder that is such a file there: `eval/labelſ.json`, `eval/Labels.json`, `eval/LABELS.JSON/notes.md`.
12. It fails one that adds or changes a path that lies in `src/`, an instruction folder or `calibration/` on those systems, or is `src/agent/assess.ts`, `package.json` or `package-lock.json` there, but is not written so, such as `Knowledge/canton/notes.md`.
13. It fails a pull request when the tree it would be merged into holds a link or a submodule that is, or lies in, `src/`, an instruction folder or `calibration/`, or is `package.json` or `package-lock.json`.

**Why the gate checks file names and links.** The gate's checks and `eval/run.ts` read each path as git writes it, while macOS and Windows ignore case and Unicode forms in file names by default. A pull request that adds `eval/Labels.json` passes every check that reads `eval/labels.json`, but a clone on those systems may read the new file as the frame. A link or a submodule in a folder the bot reads works the same way. The bot reads through a link, while the score requirement and the dirty check of `eval/run.ts` read only the paths git writes; CI's checkout leaves a submodule's files out, so the held-out guard does not read them. The checks are in `evalNames()` of `eval/guard.ts`.

**Seed.** The seed is the randomness of round `R` of the drand mainnet beacon "quicknet" (chain `52db9ba70e0cc0f6eaf7803dd07447a1f5477735fd3f661792ba94600c84e971`, genesis 1692803367, a round every 3 seconds). `R` is the first round at or after `M` plus 24 hours: `R = ceil((t - 1692803367) / 3) + 1`, with `t` that time in Unix seconds. `node eval/sample.ts --round-after-merge <M>` gives `R` and adds the 24 hours itself; `--round-at <time>` gives the round of any other time. Both take ISO 8601 with `Z` or an offset, as GitHub writes `merged_at`, and refuse a time without one, which would be read in the machine's time zone. A round's value cannot be known before a threshold of the League of Entropy's nodes signs it, so nobody knows the seed before approval or before the freeze.

1. Fetch round `R` from two relays and check that they agree:
   - `curl -s https://api.drand.sh/52db9ba70e0cc0f6eaf7803dd07447a1f5477735fd3f661792ba94600c84e971/public/<R>`
   - `curl -s https://drand.cloudflare.com/52db9ba70e0cc0f6eaf7803dd07447a1f5477735fd3f661792ba94600c84e971/public/<R>`
2. Check the BLS signature against the chain's public key (`/info`) with a drand client, or with `--beacon` (below), which checks it in `eval/beacon.ts`. `seedFrom()` in `eval/sample.ts` checks only that the randomness is sha256 of the signature.
3. The seed is the `randomness` field: 64 lower-case hex digits. `node eval/sample.ts --seed` refuses anything else.
4. If neither relay serves round `R` 7 days after its time, use the first round of drand's `default` chain (`8990e7a9aaed2ffed73dbd7092123d6f289930540d7651336225dc172e51b2ce`, genesis 1595431050, every 30 seconds) at or after the same time. With `--chain default`, `--round-after-merge`, `--round-at`, `--beacon` and `--beacon-after-merge` use that chain.

`node eval/sample.ts --beacon <R>` does steps 1 to 3 and prints the seed. It fetches the round from both relays, refuses it unless both serve it with the same value, and checks the signature against the chain's public key, which `eval/beacon.ts` holds as `/info` gives it. `--beacon-after-merge <M>` does the same for the round that `--round-after-merge <M>` gives.

**Draw.** Within each stratum, the eligible issues are sorted by `sha256("<seed>:<issue number>")` in lower-case hex, ascending; ties, which do not happen in practice, go by issue number. Each stratum takes its first issues, as many as section 4 gives. `node eval/sample.ts --seed <seed>` at the freeze commit prints the draw: the sizes, the held-out issues, the whole order of each stratum and every refused issue with its reason. Its `guard` list holds the held-out issues and their twins: the other issues with the same milestone key, in the frame or in the ledger's `sameMilestone` entries. A pull request adds that output as `eval/heldout.json`.

**Replacement.** When the grader finds that a drawn issue has no delivery report by the team at all, the next issue in the same stratum's order replaces it, in the draw's own pull request; once the draw is merged, the gate refuses that change (rule 3). `node eval/sample.ts --seed <seed> --replace <issue> --why "<reason>"` prints the draw with the replacement made and its reason in the `replaced` list, and keeps the replaced issue in `guard`. Each further replacement adds another `--replace` and `--why` pair, in the order they are made. When the delivery comment in the frame is not the team's first report, the cutoff moves to that report and nothing is replaced: an entry `{"issue", "asOf", "why"}` at the end of the draw's `cutoffs` sets it. The grader checks the issues with `earlierByAuthor` above 0 first (5 on 2026-10-28, of which only #547 is eligible). Nothing else replaces a drawn issue.

## 7. What the bot sees

On each held-out milestone the bot sees the issue only up to the team's delivery comment (P:46). The cutoff `T` is the `at` of the delivery comment in `eval/labels.json`.

- **It sees:** the title and body, and the comments created at or before `T`, each as it read at `T`; the milestone section of the proposal as it stood on `main` at `T`; and the delivered commit, or the last commit before `T` when the report names none. It also sees packages and releases, with their publish dates compared with `T`. The registry and release lists it reads also show what was published after `T`: a version or a release with its date, a tag with no date at all.
- **It does not see:** the issue's comments after `T`, the team's own follow-ups included; edits made after `T` to its body and comments; reactions; labels, votes and board moves after `T`. With a cutoff the gates, which read the issue as it is on the day of the run, do not run.
- **Edits.** GitHub returns an item's current text. For the body and each visible comment the eval reads the GraphQL `lastEditedAt`, which is null when the item was never edited. (The REST `updated_at` of an issue moves on any activity, closing included, so it says nothing about the body.) When `lastEditedAt` is null or at or before `T`, the current text is the text at `T`. Otherwise the eval reads the item's `userContentEdits`: GitHub lists its revisions newest first, the text as posted among them, and the `diff` of each holds that revision's full text. The eval takes the last revision made at or before `T` (`issueAt()` in `src/milestone/as-of.ts`). Where that revision cannot be read, because it was deleted from the history or GitHub's answer lacks the item, the item is left out and never read as it is on the day of the run: a comment is not shown, and the body is empty. The run marks the item `edited-after-cutoff`, and the eval reports the milestone apart. The title is the one the issue had at `T`, from the renames in its timeline. In the frame of 2026-10-28, 12 of the 20 in-scope sent-back delivery comments and 19 of the 61 accepted ones were edited after they were posted (`editedAfterT`), 10 and 8 of them after the first reply (`editedAfterReply`). 5 of the 15 accepted milestones eligible on that day have an edited delivery comment, none edited after a reply.
- **Reference.** The grader's reference verdict is the verdict on the delivery as the bot was shown it at `T`. The grader reads the rest of the thread only to learn what was wrong at `T`: a document published or a link fixed after `T` does not make a criterion Met, and a link broken at `T` counts as broken.
- **Pages.** A linked page that is not a thread (next item) is read as it is on the day of the run: the team's own pages and docs, a proposal file on the Fund's default branch, a commit page and its comments, a list of a label's or a milestone's issues, release notes, a thread on another forge. A file at a commit the report names reads the same on any day. The review says so once, in its notes: "Linked issues, pull requests and comments are read as they stood then; other linked pages were opened on <the day of the run>, as they are now" (`cutoffNotes()` in `src/milestone/review/review.ts`). No page is marked as read that day, and the eval reports no criterion apart for resting on one. Whether to build such marks, with the criteria that rest on a marked page reported apart, is for the teams to decide.
- **Threads and pull requests.** Under the cutoff no pass of the agent opens an issue, pull request or discussion page of any repository on GitHub, nor a link that redirects to one. That covers the site, in any format it serves them in, the API and the diff host, with their comments, reviews, timelines, events, lists and feeds, since such pages show what came after `T` (`githubThread()`, `threadRefusal()` and `fetchPageText()` in `src/agent/tools.ts`). The agent reads the milestone's own issue only through `read_milestone`, as this section describes, and `read_page` opens none of the Fund's other issues and pull requests at all. `pr_state` gives a pull request's state at `T` (`prState()`): one opened after `T` is not opened, and one is merged or closed only when `merged_at` or `closed_at` is at or before `T`. A pull request of the Fund's repository is shown without its title; another repository's shows the title it has on the day of the run. GitHub gives only the latest close, so a pull request closed at `T` and reopened later reads as open.
- **What the code checks read.** Under the cutoff the code checks read a linked issue or pull request as it stood at `T`: its state, its title and, when the report quotes it, its body and the comments made by then, each as it read then. Its counts of assignees and comments are those of the day of the run (`itemAt()` in `src/refs.ts`). A linked issue, pull request or comment that came after `T` is not reported as there at the cutoff (`itemAt()`, `commentAt()`). A link to a comment of one of the Fund's threads, the milestone's own issue included, is read the same way; the code checks leave out only a link that ends at a thread's number (`fundThread()` in `src/milestone/review/report.ts`). The attestation checks get the cutoff too: an attestation, a comment of the named account in its thread, or an edit, made after `T` does not count (`attestationChecks()` in `src/milestone/attestations.ts`, given the cutoff by `checksJob()` in `src/pipeline/checks.ts`). `traceChecks()` takes no cutoff: the gists, raw logs and CI runs it reads are read in their latest form.
- **Mode.** Eval runs are measurement runs (P:68): every criterion is checked even when the evidence check fails, nothing is posted, the board is not touched, and no run counts toward Milestone 3.

## 8. Keeping the 20 held out, and scoring a run

- **The guard.** `node eval/scan.ts --guard eval/heldout.json` fails when a number of the draw's `guard` list (a held-out issue or a twin of one) appears in `knowledge/`, `criteria/`, `prompts/`, `config/` or `calibration/`, the proposed home of the calibration data, or in the text that the code of `src/agent/` writes for the model (`GUARDED_CODE` and `codeText()` in `eval/scan.ts`). It flags every reference the scanner knows (`#N`, links, `issue N`, `issue`, `number` and `milestone` fields, YAML lists) and every bare number equal to one of them, so a data file keyed some other way still fails it. A bare number that is not an issue, such as a limit, goes in `eval/guard-allow.json` after review (`{"allow": [{"file", "number", "text": "<the trimmed line>", "why"}]}`); a reference is never excused. The guard reads the repository it belongs to from any working directory, and fails when `knowledge/`, `criteria/` or `prompts/` is missing, when it reads no file, or when a guarded file is not text. Once `eval/heldout.json` exists, the bot repository's CI runs it on every pull request and every push to main (`node eval/guard.ts`, in `.github/workflows/ci.yml`). On a pull request it guards the pull request's tree with the base branch's draw, so deleting the file in the pull request does not turn it off there, and the gate fails a pull request that deletes the file or drops or changes anything in it (section 6).
- **The reading rule.** The guard catches citations and numbers only. It cannot see a lesson taken from a held-out thread and written down without the number. So from the freeze on, nobody on either team reads the comments of a held-out issue after its delivery comment, or the bot's per-issue results on the held-out issues. The teams see each run's agreement per criterion and catch share, which is all the tolerance in [docs/design-m1.md §12](../docs/design-m1.md#12-measurement) needs; the per-issue results stay with the custodian (below). A breach is logged the same day in a `breaches` list in `eval/heldout.json` (`{"issue", "date", "by", "what"}`), and the eval reports that issue apart from then on. With both rules, later updates to the notes and the checklist never use the 20.
- **Marks.** Marks made with `/wrong` feed the next calibration only after an export that drops every held-out issue: the export of `node src/stats.ts --export <file>` reads no thread of a held-out issue or of a twin of one, and leaves out any mark that names one (`calibrationMarks()` in `src/stats.ts`).
- **Reruns.** The eval reruns on every change to the bot's instructions or model (P:46). The instructions are the files in `prompts/`, `knowledge/`, `criteria/` and `config/` (`INSTRUCTION_DIRS` in `eval/run.ts`), but for `config/test-host.json`, `config/board.json` and `config/gates.yml`, which no pass of the model is given (`NOT_INSTRUCTIONS`). The text that the code of `src/agent/` writes for the model is an instruction too: its string literals and property names (`codeText()` in `eval/scan.ts`). `calibration/` is not among them, since the bot never reads it. The model is `DEFAULT_MODEL` in `src/agent/assess.ts`. CI holds each such change to a score: on a pull request that changes the instructions or the model, `node eval/guard.ts --require-score` fails unless the grader's summary of a held-out run of the change comes with it. The summary is `eval/summary.json`, alone in the pull request's last commit, on top of the commit it scored, so a change made after the score, a merge of the base branch included, needs a score of its own. The tolerance gate then holds the score to the baseline ([docs/design-m1.md §12](../docs/design-m1.md#12-measurement)). The baseline and the draw are the base branch's `eval/baseline.json` and `eval/heldout.json`, so a pull request moves neither its own bar nor the held-out list. `.github/CODEOWNERS` names the Foundation's admins (`@canton-foundation/admins`) as the reviewers of every change to the baseline, the draw and the summary, until another reviewer from outside both teams is named; that binds once branch protection on main requires the code owners' review. On a push to main the gate runs the held-out guard alone. Until the draw and the first baseline exist, the score checks are skipped, and the gate prints which changes would need a score.
- **Grading.** A grader from outside both teams records the reference verdict of each criterion first, on the delivery as it stood at `T` (section 7, using the rest of the thread only to learn what was wrong then), and never sees the bot's output before that. Step 1 of the sheet (`node eval/grade-sheet.ts blind`) holds the milestone's criteria and the links of its delivery report, both as the bot read them, with the address of each delivery comment, and none of the bot's checks, verdicts or notes. The grader publishes the sha256 of step 1 (`hash`) before step 2 (`reveal`) shows the bot's lines. The scorer checks that order only where it reads step 2, for the Milestone 1 grader score of a measurement: there it refuses a step 1 that changed after the reveal (`scoreM1Milestone()` in `eval/score.ts`). Agreement and the catch share read step 1 alone, so on a run of the held-out 20 no code compares a step 1 with the hash published before its reveal. Once a baseline exists, the tolerance gate refuses a score against step-1 sheets other than the baseline's (`toleranceGate()` in `eval/guard.ts`).
- **Custody (proposed; the teams decide with Foundation staff).** The custodian is the grader, who runs the blind and reveal steps, keeps the sheets, the scorer's `detail.json` and the run's folder, and gives the teams and CI only the scorer's `summary.json`. The run's folder holds the per-issue results: each milestone's result (`milestones/<issue>.json`), its jobs' files and the transcripts of its model passes (`milestones/<issue>/`), and `manifest.json`, which lists each milestone with its status and flags. None of these files is uploaded as an Actions artifact or committed. A run of the held-out 20 is sealed. The runner, the scorer and the sheet tool write its files only outside the repository or in its gitignored output folders (`assertSealedOut()` in `eval/run.ts`). The runner prints counts only, and the summary of a held-out run gives no figures for the milestones reported apart, only how many there are.
- **Agreement.** A criterion agrees when the bot's outcome is one that step 1 accepts (`acceptable()` in `eval/score.ts`, P:68): a heads-up where deciding the criterion needs a quality call, otherwise the grader's own verdict, and Can't verify as well where the grader says the bot could not have checked it. A criterion with no verdict never agrees.
- **The catch rule.** A sent-back milestone counts as caught when the bot's report raises a problem the reviewers raised before acceptance (`caughtBy()` in `eval/score.ts`). In step 1 of a sent-back milestone the grader lists each problem a reviewer raised before the acceptance point (R1 to R3, section 2) on the delivery as it stood at `T`. Each problem has a target: a criterion of the sheet, or an item of the evidence checklist (`criteria/evidence-checklist.json`, such as EC-08) for something the report lacked. The bot raises a problem on a target when:
  - on a criterion, its verdict is Not met or Partly met; or Can't verify for a reason that lies in the delivery (`PRIVATE_REPOSITORY`, `LOGIN_OR_BOT_WALL` or `NOT_FOUND_AFTER_SEARCH`); or its evidence check finds no evidence for the criterion (EC-G2) or reads that it was not delivered;
  - on a checklist item, its evidence check finds the item missing, whether or not that would stop an ordinary review.

  On their own, none of these catches: Met, a heads-up, Can't verify for the bot's own limits (`NEEDS_DEVICE`, `NEEDS_SHARED_NETWORK`, `NEEDS_CREDENTIALS`, `PRIVATE_DATA`, `LOCALNET_FAILED`, `LOCALNET_LACKS`, `RUN_NOT_AVAILABLE`, `USAGE_OR_AFFILIATION`), no verdict, or a code-check finding. A Can't verify that cites several reasons catches when any one of them lies in the delivery, and its step-2 line names them all, whatever the order the agent recorded its claims in. Evidence the evidence check cannot open (its status `cant_verify`) catches only through a Can't verify verdict for a reason that lies in the delivery. The status `process`, which the evidence check gives a criterion that only says how the Fund decides, catches nothing; a verdict on such a criterion still counts as on any other, and so does a checklist item its words ask for. Matching is by target, not by words: a Not met for another reason on the same criterion counts too. A criterion of the sheet is matched to the bot's item with the same id and text, else the same text (`pairs()`), so one the bot did not read cannot be caught. The rule is mechanical and the same on every rerun, which is what the tolerance gate compares.
- **Problems raised on accepted milestones.** The catch share is read with its counterpart, `flaggedAccepted` in the summary: on how many accepted milestones the bot raised a problem anyway, by the same rule on any criterion or checklist item, or with an evidence check that would stop an ordinary review. A bot that raised problems everywhere would catch every sent-back milestone; this figure shows it.

## 9. Reproducing the draw

1. Check out the bot repository at the merge commit of the freeze pull request.
2. `node eval/sample.ts` prints the eligible issues of each stratum and the sizes.
3. `node eval/sample.ts --round-after-merge <M>` gives `R`, with `M` as GitHub returns it, `Z` included. Fetch and check round `R` as in section 6: `node eval/sample.ts --beacon-after-merge <M>` does both and prints the seed, and `--chain default` takes the fallback chain of section 6, step 4.
4. `node eval/sample.ts --seed <randomness>` prints the draw, with a `--replace <issue> --why "<reason>"` pair for each entry of the draw's `replaced` list, in its order; compare it with `eval/heldout.json`.
5. Without this code: for each eligible issue `N`, `printf '%s:%s' "$SEED" "$N" | shasum -a 256`; sort each stratum by the hash and take the first issues of each.

## 10. Open questions

- Which three past milestones Obsidian's AI model read on 14 October 2026 (P:103): they belong in the development ledger. When: before the freeze.
- Obsidian has no list, like FTP's draft list (section 3, Sources), of the milestones on which it is named as a user or posted feedback. When: before the freeze.
- Whether #285's report is elsewhere, as `deliveryComments()` finds no delivery comment on it, and whether a report in the issue body should count as the delivery comment, with the cutoff at the issue's creation (section 1 refuses such an issue). When: before the freeze.
- The name `calibration/` for the calibration data, which is proposed, not decided. When: before the first export of `/wrong` marks.
- Whether the notes under Sources (section 3) are published: the ledger cites them, they are not in this repository, and section 2 restates the label rule. When: before the freeze.
- Candidates of the Milestone 1 measurement that are tied to a team. FTP is the champion of PR #46 by the rule in [docs/design-m1.md §4](../docs/design-m1.md#4-people), and #510 and #511 are LocalNet candidates (section 3, Sources). Obsidian is a design partner of Hacken's grant, and #874 is one of the three LocalNet picks for the Milestone 1 measurement. When: before the Milestone 1 measurement.
