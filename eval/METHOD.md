# The held-out evaluation: method

This document describes how the bot is evaluated on past milestones that it has never seen. It describes what the `dfreview eval` commands do. The code is in `src/Dfreview/Eval/`, and the tests in `test/Dfreview/Eval/` pin the numbers quoted here.

The grant proposal requires the method to be published before the held-out milestones are chosen. Nobody, including the two teams, should be able to influence which milestones are chosen or to tune the bot on them.

## Files

| File | Contents |
|---|---|
| `eval/labels.json` | The *frame*: the list of past milestone issues, most of them labelled as accepted or sent back. |
| `eval/exclusions.json` | The *exclusion ledger*: issues that may never be held out, with the reason for each. |
| `eval/heldout.json` | The *draw*: the seed, the sizes, the held-out issues, and the guard list. This file does not exist until the draw is made. |
| `eval/baseline.json` | The score that later runs are compared against. It is null until the first graded run. |

## 1. The frame and the pool

The frame was recorded on 2026-10-28. It contains 125 closed issues, of which 109 have a delivery comment.

The *pool* is the set of issues in the frame that are eligible to be held out. An issue is left out of the pool for the first of these reasons that applies:

1. **Excluded.** The ledger lists the issue in any category.
2. **Same milestone.** Another issue for the same milestone is excluded. (The category `outOfScope` does not count for this rule.)
3. **Out of scope.** The issue is not of kind `project` or `da-187-monthly`.
4. **No stratum.** The issue is labelled neither accepted nor sent back.
5. **Low confidence.** The label's confidence is below what the plan requires.
6. **No delivery.** The issue has no delivery comment.

On 2026-10-28 the pool contained 15 accepted issues (208, 209, 210, 243, 245, 247, 271, 284, 434, 436, 437, 477, 547, 561 and 618) and one sent-back issue (250).

## 2. The exclusion ledger

An issue goes on the ledger as soon as anyone on either team runs the bot on it or reads the review comments under its delivery report. This includes every issue cited in the knowledge pack or the evidence checklist, and every milestone of the two teams' own grants. Reading the comments only to set a label in `eval/labels.json` (section 3) does not count, if the reader writes nothing outside `eval/`.

One exception is proposed and not decided yet: what a team member reads or comments on as a voting member of the committee does not go on the ledger, if that member writes nothing that goes into the bot and sets no label before the freeze (section 4). Without this exception issue 250, the only eligible sent-back one, is out.

The ledger only grows. An issue stays excluded even if the text that cited it is later removed, because what was learned from it remains in the bot.

Two issues for the same milestone are called *twins*. Excluding one issue also keeps its twins out of the pool.

## 3. Strata and sizes

The pool is divided into two strata: accepted milestones and sent-back milestones. Only labels with high confidence are used.

A milestone was *sent back* when, between its delivery comment and its acceptance, a reviewer asked for a fix because something was missing, not met or could not be checked, or held the vote or the issue or voted against the milestone for a reason that lies in the delivery, and the team then changed something or the milestone was never accepted. A reviewer is Foundation staff, a voting member of the committee or their alternate, the champion, or someone who reviews for Digital Asset or the Security SIG. Every other accepted milestone is *accepted*. A label has high confidence when the case is clear: a sent-back milestone was accepted only after the fix or never, and an accepted one was taken as it stood, with no criterion waived and nothing put off.

Twenty milestones are held out. The draw takes every eligible sent-back issue, up to ten, and fills the remainder with accepted issues.

The draw refuses to proceed, and draws nothing, in two cases:

- there is no eligible sent-back issue, because the share of sent-back milestones caught could not then be measured;
- there are too few accepted issues to reach twenty.

With the pool as it stood on 2026-10-28 (one sent-back issue and 15 accepted), the draw refuses for the second reason. The draw therefore has to wait until the pool is large enough.

## 4. The seed

The draw is determined by a seed that nobody can know or influence before the frame and the ledger are fixed for it. The seed comes from the public randomness beacon drand (the `quicknet` chain).

The *freeze* is the pull request that adds the milestones closed since 2026-10-28 to the frame, with their labels, and brings the ledger up to date. Only the first freeze counts, and the draw is made from the frame and the ledger as its merge leaves them. Let `M` be the time of that merge. The round used is the first `quicknet` round at or after `M` plus 24 hours:

```
R = ceil((t - 1692803367) / 3) + 1      where t = M + 24 hours, in Unix seconds
```

The round is fetched from two independent relays, `api.drand.sh` and `drand.cloudflare.com`. Both must return the same round with the same randomness, signature and previous signature. The seed is the round's randomness. It is accepted only if it consists of 64 lower-case hexadecimal digits and equals the SHA-256 hash of the signature's bytes.

**Limitation:** the code does not verify the beacon's BLS signature. It relies on the two relays agreeing and on the hash check.

## 5. The draw

Within each stratum, the eligible issue numbers are sorted by `sha256("<seed>:<issue number>")`, written in lower-case hexadecimal. Ties are broken by issue number. Each stratum then takes as many issues from the front of its list as section 3 allows.

`heldout.json` also records:

- the *guard list*: the held-out issues together with their twins;
- the full sorted order, so that if a held-out issue turns out to be unusable, it can be replaced by the next issue in the order.

## 6. What the bot sees

A held-out milestone is reviewed with this command:

```
dfreview review <issue> --dry-run --mode measure --as-of <cutoff>
```

The cutoff is the time of the issue's first delivery comment. The bot sees the issue's title and body and the comments posted up to the cutoff. It reads the proposal as it was at the cutoff, and it reads the delivered commit. It does not see later comments. Package versions and GitHub releases published after the cutoff are left out, but not a later tag, since GitHub's list of tags gives no time. An issue or a pull request that the report cites and that was closed after the cutoff counts as open. One of another repository that was opened after the cutoff is not read. The gates are not run, because they read the issue's current state. A measurement run posts nothing. The scorer refuses a run whose cutoff is not the one its step 1 sheet was made at or, where `eval/labels.json` records it, the time of the first delivery comment.

**Limitations:**

- If a comment was posted before the cutoff and edited after it, the bot reads its last revision by the cutoff and holds it to that revision's time. A comment whose revision cannot be read is left out, and the run records how many comments this affects.
- Pages that the report links to, other than the Fund's issues, pull requests and discussions, those to which such a page or a delivered file links, and the pages on GitHub of any repository other than the Fund's and the bot's own, such as the releases of a delivered one or a comparison with its default branch, are read as they are on the day of the run. So the bot can see there what came after the cutoff, such as a later comment in an issue that was opened before it, a discussion of another repository that was opened after it, or what GitHub's API answers of a later issue. What a page outside GitHub shows counts as there at the cutoff, except a part that a source says came later.

## 7. Grading and scoring

A grader from outside both teams grades each run in two steps. `eval/GRADER.md` gives the grader the commands in the order they are run.

**Step 1 (blind).** The grader receives a sheet that lists the criteria as the bot read them, the links in the delivery report, and the address and time of each delivery comment. The sheet contains none of the bot's checks, verdicts or notes. For each criterion, the grader records their own verdict, whether the criterion could have been checked at all, and whether it needs a quality judgement. For a sent-back milestone, the grader also records the problems that the reviewers raised.

**Step 2 (reveal).** Once step 1 is complete, the grader posts its SHA-256 hash in a comment on GitHub. The reveal reads that comment, and refuses unless the comment holds the hash and was posted or last edited before the reveal. The grader then receives the lines of the bot's report and judges each one as correct, wrong or not useful. The step 2 sheet records the hash of step 1, the comment's address and time, and the hash of the lines. The scorer refuses a step 1 or a step 2 that no longer matches what the reveal recorded, and anyone can open the comment to see that step 1 came first.

### Agreement per criterion

The bot agrees with the grader on a criterion when:

- the criterion needs a quality judgement and the bot gave a heads-up; or
- the criterion could not have been checked and the bot said "Can't verify"; or
- the criterion needs no quality judgement and the bot gave the same "Met", "Partly met" or "Not met" as the grader.

A criterion for which the bot gave no verdict never counts as agreement.

### Sent-back milestones caught

A sent-back milestone counts as *caught* when the bot raises at least one of the problems that the reviewers raised.

If the problem concerns a criterion, the bot catches it by giving that criterion one of the following:

- "Not met" or "Partly met";
- "Can't verify" for a reason that lies in the delivery (`PRIVATE_REPOSITORY`, `LOGIN_OR_BOT_WALL` or `NOT_FOUND_AFTER_SEARCH`);
- an evidence-check result of "no evidence" or "not delivered".

If the problem concerns an item of the evidence checklist, the bot catches it when the evidence check reports that item as missing.

A "Met" verdict, a heads-up, a "Can't verify" caused by the bot's own limits, a missing verdict, and the code checks never catch a problem.

### Overall agreement

Overall agreement is the mean of the two strata's agreement rates, weighted by the number of eligible issues in each stratum, counted from the frame and the ledger as they are when the runs are scored. It is not the rate over all criteria pooled together. The summary reports both strata's rates and the number of sent-back milestones caught.

### The Milestone 1 score

For the grant's Milestone 1 measurement, each line of the bot's report is scored, except its lines on runs:

- A verdict line is correct when the bot's verdict is acceptable under the agreement rule above and the grader judged the line "correct" or "not useful".
- Any other line is correct when the grader judged it "correct" or "not useful".
- A criterion with no verdict counts as one incorrect verdict line.

The bar is 85%, computed in integers as `correct * 100 >= total * 85`. A report with no lines does not pass. The summary gives the score for all lines, for verdict lines alone, and for all other lines alone.

### What the Milestone 1 measurement counts

The measurement scores this grant's own delivery and at least ten milestones of other grants, three of them with LocalNet steps that the bot ran (REQ-2 in `docs/requirements-m1.md`). Held-out milestones, their twins and the two teams' own milestones (the ledger's `team` and `teamAffiliated`) other than this grant's do not count. Twins count once, through one with LocalNet steps where there is one; the scorer knows an issue's milestone from `eval/labels.json`, or else from an entry of the ledger that names the issue.

The grader, or someone outside both teams whom the grader names, starts each run in the Fund's repository, or on a machine of their own with the command of section 6 and `--actor` with their GitHub login (`eval/GRADER.md`, step 2). A run that names nobody, whose starter the Fund's lists make staff of either team, or whose start does not record whether staff started it, does not count, and the Milestone 1 totals leave it out.

The one exception is this grant's own milestone, issue 1141 (Milestone 1): it is graded from the review the bot posted on its issue, whoever started that review. The ledger lists it under pull request 912 with 1142 and 1143, Milestones 2 and 3, and the scorer counts a scored run of any of the three as the own delivery.

## 8. The tolerance and the gate

`config/limits.json` sets the tolerance. A change fails the gate if, compared with the baseline:

- overall agreement falls by more than 5.0 percentage points; or
- the number of sent-back milestones caught falls by 2 or more.

The gate refuses to compare a score that was computed on different milestones or with different weights than the baseline.

A change needs a fresh score if it touches `prompts/`, `knowledge/`, `criteria/`, `src/Dfreview/Agent/`, or `config/` (other than `config/test-host.json`, `config/board.json` and `config/gates.yml`). The pull request brings the score along as `eval/summary.json`, the file that `dfreview eval score` writes. CI checks that this file is there and compares it with the baseline. It does not see whether the score was made for this change, so whoever reviews the pull request checks that.

While `eval/baseline.json` holds no score, the gate passes every change. The score of the first graded run is written there by hand, in a pull request of its own.

## 9. The guard

The guard makes sure that no held-out milestone leaks into what the bot learns from. It reads `knowledge/`, `criteria/`, `prompts/`, `config/` and `docs/calibration.md`, and it fails if any held-out issue or twin is referred to. It recognises `#N`, `.../issues/N`, `.../pull/N`, "issue N", lists such as "issues N, M and K", ranges, and bare numbers.

Because the guard matches bare numbers, avoid writing other numbers in those folders where a word will do.

Until `eval/heldout.json` exists there is nothing to guard, and the guard succeeds.

## 10. Commands

| Command | What it does |
|---|---|
| `dfreview eval pool` | Prints the eligible issues in each stratum, the sizes, and the reason each other issue was left out. |
| `dfreview eval draw --seed HEX [--out FILE]` | Prints the draw for the given seed. With `--out` it also writes it to the file. |
| `dfreview eval draw --merged-at TIME [--out FILE]` | Fetches the beacon round one day after `TIME` and prints its draw. With `--out eval/heldout.json` it also writes that file. |
| `dfreview eval guard [ROOT] [--heldout FILE]` | Exits with status 1 if a held-out issue is referred to, 2 if there is a draw and `ROOT` is not the bot repository, and 0 otherwise. |
| `dfreview eval sheet blind --run DIR --out FILE` | Writes the step 1 sheet from a run folder, without the bot's verdicts. |
| `dfreview eval sheet reveal --step1 FILE` | Prints the hash of a complete step 1, to post in a comment on GitHub. It refuses if step 1 is incomplete. |
| `dfreview eval sheet reveal --step1 FILE --published URL --run DIR --out FILE` | Writes the step 2 sheet. It refuses if step 1 is incomplete, or if the comment at `URL` did not hold step 1's hash before the reveal. |
| `dfreview eval score --runs DIR --sheets DIR --out FILE` | Scores the runs against the sheets. `DIR` contains one sub-folder per issue. Writes the summary and prints the rates, the number caught, and the Milestone 1 score. |
| `dfreview eval gate --summary FILE [--changed FILE]...` | Compares a summary with the baseline. Each `--changed` file lists changed paths, one per line. Exits with 0 if there is nothing to check or the score is within tolerance, 1 if the score fails or a required score is missing, and 2 if the score cannot be compared. |
