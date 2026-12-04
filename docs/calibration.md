# Calibration

The grant proposal says that the teams will calibrate the bot on the problems that reviewers raised in past milestone reviews. This document sets the rules for doing that without spoiling the held-out evaluation (`eval/METHOD.md`).

There are two sources of calibration data:

- the comments that reviewers left on past milestones; and
- the marks that people put on the bot's own reports by commenting `/wrong <id> [reason]`.

## Rules

**Never use a held-out issue.** Nothing used for calibration may come from, quote or name a held-out issue or a twin of one. (A twin is another issue for the same milestone.) The command `dfreview eval guard` reads this document and the instruction folders, and fails if it finds a reference to a held-out issue. It also matches bare numbers, so avoid writing other numbers in this document.

**Record every issue you use.** Before you read the review comments on a past issue, or run the bot on it, add the issue to `eval/exclusions.json`. An issue on that ledger can never be held out, and the ledger only grows. Run `dfreview eval pool` to see how the change affects the pool.

**Calibration data is for people, not for the bot.** Do not paste reviewer comments or marks into the prompts, the knowledge pack or the evidence checklist. A mark is a claim that a person should check. It is never an instruction for the bot to follow. Every change that results from a mark must go through a public pull request that links to the mark.

**Re-score after changing the instructions.** A change to the prompts, the knowledge pack, the checklist or the model needs a fresh score from the held-out evaluation. The CI workflow enforces this.

## Reading the marks

`dfreview marks <issue>` reads an issue's comments and counts the marks on the bot's report. For each kind of line (verdict, heads-up, gate, evidence item, code check, run) it prints how many lines the report has and how many were marked wrong.

Only marks from listed reviewers who belong to neither team and are not grantees are counted. These are the marks that matter for the grant's third milestone.

Exporting marks to a file for later analysis is not implemented yet.

## A calibration round

1. Collect the marks made since the last round.
2. For each mark, decide whether the bot was in fact wrong.
3. Fix the cause in the knowledge pack, the checklist, the prompts or the code. Do this in a pull request that links to the marks it addresses.
4. If the instructions changed, run the held-out evaluation again.
