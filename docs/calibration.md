# Calibration

The grant proposal says that the teams will calibrate the bot on the problems that reviewers raised in past milestone reviews. This document sets the rules for doing that without spoiling the held-out evaluation (`eval/METHOD.md`). What the calibration found, and what was changed for it, is in [calibration-result.md](calibration-result.md).

There are two sources of calibration data:

- the comments that reviewers left on past milestones; and
- the marks that people put on the bot's own reports by commenting `/wrong <id> [reason]`.

## Rules

**Never use a held-out issue.** Nothing used for calibration may come from, quote or name a held-out issue or a twin of one. (A twin is another issue for the same milestone.) The command `dfreview eval guard` reads this document and the instruction folders, and fails if it finds a reference to a held-out issue. It also matches bare numbers, so do not write any other numbers in this document.

**Record every issue you use.** Before you read the review comments on a past issue, or run the bot on it, add the issue to `eval/exclusions.json`. An issue on that ledger can never be held out, and the ledger only grows. Run `dfreview eval pool` to see how the change affects the pool.

**Calibration data is for people, not for the bot.** Do not paste reviewer comments or marks into the prompts, the knowledge pack or the evidence checklist. A mark is a claim that a person should check. It is never an instruction for the bot to follow. Every change that results from a mark must go through a public pull request that links to the mark.

**Re-score after changing the instructions.** A change to the prompts, the knowledge pack, the checklist, the code of the model passes, the model or most other settings needs a fresh score from the held-out evaluation (`eval/METHOD.md`). CI fails a change without one once `eval/baseline.json` holds the score of the first graded run. Until then it passes every change.

## Reading the marks

`dfreview marks <issue>` reads an issue's comments and counts the marks on the bot's report. For each kind of line (verdict, heads-up, gate, evidence item, code check, run) it prints how many lines the report has and how many were marked wrong. Under the counts it lists every mark: its link, who made it and who they are on the issue (listed reviewer, grantee, team staff or not listed), and what it names and the line that is. It refuses a held-out issue and a twin of one, as the draw's guard list in `eval/heldout.json` gives them, before it reads anything of the issue; until the draw is made, it refuses no issue.

Only marks from listed reviewers who belong to neither team and are not grantees count. These are the marks that matter for the grant's third milestone.

`dfreview marks <issue> --jsonl` prints one JSON line per mark instead, in the prototype's `marks.jsonl` format. It leaves out a mark that names no line of the report, where the prototype kept one that named a criterion label or a verdict, heads-up or code check that a later run dropped. A line's `criterion` is a criterion label, never the rule of a code check. This version has no value for some fields of that format and leaves them out: a line's verdict, text and check, whether a later run dropped the line, whether a measurement reviewer made the mark, and the teams' answer.

## A calibration round

1. Once a week, FTP reads the marks of every issue the bot has reviewed, with `dfreview marks`.
2. For each mark, decide whether the bot was in fact wrong.
3. Fix the cause in the knowledge pack, the checklist, the prompts or the code. Do this in a pull request that links to the marks it addresses.
4. If the instructions changed, run the held-out evaluation again.

FTP answers every mark in a comment on the same issue. The answer links the mark, and names the change it led to or says why the line stands.

## The evidence checklist

Each quarter a pull request adds to `criteria/evidence-checklist.json` what reviewers asked for on milestones closed since the last update, outside the held-out ones and both teams' own. Each item it adds links the comments it comes from, in `asked_in`, with a summary of each. The rules above hold for it too.
