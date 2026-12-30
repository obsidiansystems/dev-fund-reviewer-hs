# Grading the Milestone 1 measurement

This page is for the grader of the Milestone 1 measurement, who comes from outside both teams that build the bot. It gives the commands in the order you run them. `eval/METHOD.md` is the method behind them. Its section 7 says which milestones and runs count.

For each milestone you first record your own verdicts, on a sheet that shows nothing of the bot's. Then you publish a hash of that sheet. Only then do you see the bot's lines, and you judge each one.

## What you need

- A GitHub account.
- A Linux machine on x86-64 with Nix, to make the sheets and the score with the bot's program. It builds only there (`flake.nix`). If you have none, ask the teams for one that only you can log in to, since nobody else may see your step 1 before the reveal.
- Write access to the Fund's repository, or somebody from outside both teams who has it and starts the runs for you, such as Foundation staff.

The runs use the teams' model key and Obsidian's test host, so they need no key and no test host of yours. For your own verdicts you may have to run a milestone's steps yourself, some of them on a LocalNet, since the logs of the bot's runs stay closed to you until the reveal.

## What you get

For each milestone:

- a run folder, with the files that the bot's jobs wrote;
- step 1, a sheet with the milestone's criteria and the links of its delivery report, as the bot read them, and none of the bot's checks, verdicts or notes;
- step 2, the bot's lines, once you have published the hash of a finished step 1.

At the end you get the score. It is printed, and written to `summary.json`.

## Which milestones

You grade this grant's own milestone, issue 1141, and at least ten milestones of other grants, three of them with LocalNet steps that the bot ran. Apart from this grant's own, the two teams' milestones do not count: the ledger `eval/exclusions.json` lists them in the categories `team` and `teamAffiliated`. Held-out milestones do not count either: `eval/heldout.json` lists them once the draw is made. Two issues of one milestone, such as a tranche and a tracker copy, count as one. The score finds such twins only among the issues that `eval/labels.json` or an entry of the ledger gives a milestone, so for any other issue check on GitHub that you grade no second issue of its milestone. The score tells you whether your set is enough, and what is missing.

Before the bot runs on a milestone, the ledger must list it, so that the draw never picks it. If it does not, ask the teams to add the issue to the category `measurement`. That category already lists candidates whose steps need a LocalNet. Leave out those that the ledger also lists in `team` or `teamAffiliated`: they do not count.

## 1. Build the bot

Use the repository and the commit that the runs use, `REVIEWER_REPOSITORY` and `REVIEWER_SHA` in the Fund's `.github/workflows/dfreview-review.yml`:

```
git clone https://github.com/<repository> bot
cd bot
git checkout <commit>
nix --extra-experimental-features 'nix-command flakes' build
```

The build runs the tests. It takes four to six minutes (`TODO.md`). The program is `result/bin/dfreview`. Run every command below in the folder `bot`.

## 2. Run the bot on a milestone

The examples use issue 554. The run needs a cutoff: the time of the issue's first delivery comment. The bot sees the issue only up to it. Find it in `eval/labels.json`:

```
grep '"number": 554,' eval/labels.json
```

The cutoff is the `at` inside `delivery` on the line that `grep` prints, here `2026-07-23T00:24:53Z`. For an issue that `eval/labels.json` does not list, take the time from GitHub. Copy the address of the first delivery comment, which is the grantee's first comment that reports the milestone as delivered. The number after `#issuecomment-` is the comment's id. Then:

```
curl -s https://api.github.com/repos/canton-foundation/canton-dev-fund/issues/comments/<id> | grep -o '"created_at": *"[^"]*"'
```

You, or somebody from outside both teams whom you name, start the run in the Fund's repository. In its Actions tab choose "Dev Fund Reviewer (review)", then "Run workflow", and fill in three fields:

- "The milestone issue's number" (`issue`): `554`
- "review, or measure" (`mode`): `measure`
- "an ISO time" (`as_of`): the cutoff

The run posts nothing and may take up to 120 minutes (`config/limits.json`). Start the next one when it has ended, since the test host tests one review at a time. The run does not count when staff of either team started it, or when the Fund's list of reviewers, `.github/dev-fund-reviewer/reviewers.yml`, is not there or names nobody, as nothing then shows who is staff.

When it has ended, download from its page the artifacts `dfreview-start`, `dfreview-checks`, `dfreview-evidence`, `dfreview-sandbox`, `dfreview-assess` and `dfreview-final`. There is no `dfreview-sandbox` when the test host gave no result. The milestone then does not count as one with LocalNet steps. Without a `dfreview-final` the review failed, so start it again. GitHub keeps them for 90 days (`fund/workflows/dfreview-review.yml`). Put the archives in the folder `bot` and unpack them all into the run folder. The archives of every run have the same names, so the loop removes each one once it is unpacked:

```
mkdir -p runs/554
for name in start checks evidence sandbox assess final; do unzip dfreview-$name.zip -d runs/554 && rm dfreview-$name.zip; done
```

The run folder `runs/554` holds the bot's verdicts, and `final.md` there is the comment it would post. Do not open these files before the reveal. Steps 3 and 5 show you what you need, in the right order. But first run `grep -c '"model": ""' runs/554/verdicts.json`. If it prints `1`, the model gave no verdicts, for example because the key had reached its spending limit, and the run has to be started again.

### On a machine of your own

You can run the bot yourself instead, with a GitHub token that can read public repositories and an Anthropic API key of your own. One run may spend up to USD 25 on the model.

```
export GITHUB_TOKEN=<your token>
export ANTHROPIC_API_KEY=<the model key>
result/bin/dfreview review 554 --dry-run --mode measure --as-of 2026-07-23T00:24:53Z --actor <your login> --dir runs/554
```

Without `--actor` the run does not count. Add `--sandbox` where the bot must run the milestone's LocalNet steps. The bot then builds and runs the team's code, so the machine must be set up as `sandbox/README.md` describes.

## 3. Fill in step 1

```
mkdir -p sheets/554
result/bin/dfreview eval sheet blind --run runs/554 --out sheets/554/step1.json
```

Open `sheets/554/step1.json`. Judge the delivery as it stood at the cutoff, from the issue up to then and the links of its report. Read the code at the tag or commit that the report names, or else the branch that its links name, or else the default branch, as it was at the cutoff. The page `https://github.com/<owner>/<repository>/activity` lists the pushes to it with their times. The date of a commit does not say when it reached the branch. A link to `main` shows today's code. A web page outside GitHub has no history, so take what it shows as there at the cutoff, except a part that a source says came later. The date of a page's version, last change or newest data does not say that a part came then. If the report was edited after the cutoff, GitHub keeps its earlier text under `edited` at the head of the comment. Add these fields to each entry of `criteria`:

- `verdict`: `met` when all that the criterion asks for was delivered as written, `partly` when some of it was and some is missing or different, `not_met` when none of it was, and `cannot_verify` when even you cannot decide it from what was there at the cutoff. The report's own word is no proof. A part that you could not check is not missing. When the rest was delivered, the verdict is then `cannot_verify`, not `partly`;
- `checkable`: `true` when the bot could have checked it from public sources, the delivered code, or its test environment with LocalNet, and `false` otherwise. `sandbox/README.md`, under "A run that needs a node", says what that LocalNet holds;
- `why`: when `checkable` is `false`, why a bot could not check it;
- `qualityCall`: `true` when deciding it needs a person's quality call, such as how clear or how complete the docs are. A missing document or a missing part needs none.

A heads-up is what the bot gives in place of a verdict where a criterion needs a person's quality call. With `cannot_verify`, only a "Can't verify" from the bot where `checkable` is `false`, or a heads-up where `qualityCall` is `true`, can agree with you. Do not change a mark for that.

`note` is for your own words. The criteria of a milestone are the items of its section in the approved proposal, and the proposal's acceptance criteria that name it or hold for every milestone. One that names only other milestones is judged with those. Any other is for the whole grant and is judged with the last milestone. When a criterion names the committee or its delegate only as the one who confirms something, judge that thing itself, not whether they confirmed it. If the bot's list misses a criterion, copy an entry, give it the id `X1`, `X2` and so on, the `kind` `added` and the criterion's `text`, and fill it in like the others. An entry without `id`, `kind`, `text` or `note` stops the reveal.

A criterion from `test/fixtures/eval-run/checks.json`, as step 1 gives it, and as you fill it in:

```
{"id": "A1", "kind": "acceptance", "line": 1, "note": "", "text": "The tool runs."}
{"id": "A1", "kind": "acceptance", "line": 1, "note": "", "text": "The tool runs.", "verdict": "met", "checkable": true, "qualityCall": false}
```

Your marks decide when the bot agrees with you (`eval/METHOD.md`, section 7). It agrees when the criterion needs a quality call and it gave a heads-up, or when the criterion could not have been checked and it said "Can't verify", or when the criterion needs no quality call and it gave the same "Met", "Partly met" or "Not met" as you.

When `stratum` is `sent-back`, finish your verdicts first. Then read the comments below the delivery comment, and list in `problems` the problems that the reviewers raised before the milestone was accepted. `eval/METHOD.md`, section 3, says who is a reviewer. The `target` of a problem is the id of a criterion, or of an item of the evidence checklist (`criteria/evidence-checklist.json`). For example:

```
"problems": [{"target": "EC-G1", "note": "no release link"}]
```

Last, write your GitHub login in `grader` and the time you finish in `recordedAt`. Keep step 1 to yourself. Its `salt` keeps anyone from reading your verdicts from the hash you publish.

## 4. Publish the hash of step 1

```
result/bin/dfreview eval sheet reveal --step1 sheets/554/step1.json
```

If step 1 is not finished, this lists what is missing. Otherwise it prints the hash of step 1. The hash leaves out white space and the order of the fields, so `sha256sum` of the file gives another. Post the printed hash in a comment on a public issue or pull request on github.com, for example an issue opened for the measurement in the bot's repository. The reveal reads the comment without a token, so it must be public. Copy the comment's address with Copy link in its menu. It looks like `https://github.com/<owner>/<repo>/issues/<n>#issuecomment-<id>`.

Then reveal the bot's lines:

```
result/bin/dfreview eval sheet reveal --run runs/554 --step1 sheets/554/step1.json --published '<address of the comment>' --out sheets/554/step2.json
```

The reveal refuses unless the comment holds the hash and was posted, or last edited, before the reveal. From now on, change nothing in step 1. Do not edit or delete the comment: it is the public proof that step 1 came first.

## 5. Judge each line of step 2

Open `sheets/554/step2.json`. Each entry of `lines` is one line of the bot's report. Add a `judgment` to each:

- `correct`: what the line says is true of the delivery at the cutoff, and each source it names says it;
- `wrong`: something in the line is false, even if it is one word such as `every`, or a source does not say what the line claims. What the line leaves out does not make it wrong;
- `not_useful`: the line is true, but it tells a reviewer nothing that helps decide the milestone. It scores as correct.

A line without a judgment counts in the total, and not as correct. You may write in `note`. Change nothing else: the scorer refuses a step 2 whose lines changed.

For a verdict line, judge its reason and its sources. Do not judge its verdict, since the scorer holds it to your step 1. GitHub shows no line numbers in a report, so find a source such as `line 32 of the delivery report` by its words, which `runs/554/final.md` quotes under "What the sources say". If the line names a run, such as `a1`, the run's log is `runs/554/logs/a1.log`. The number of passed tests is the sum of the totals in the log, less the tests that only printed that they skipped their work.

One line of each kind, from the tests' data (`test/Dfreview/Eval/Sheet/RevealSpec.hs`):

- A verdict: `{"id": "verdict:A1", "item": "A1", "kind": "verdict", "note": "", "text": "Met. The README shows the command. Sources: [README.md says it runs](<https://example.test/readme>)."}`. Open the source. If the README at the delivered commit shows the command, the line is `correct`.
- A heads-up, of the kind `verdict` too: `"text": "Heads-up. Checked: README.md at the delivered commit. Found: The guide is two pages long. Sources: [README.md says it runs](<https://example.test/readme>)."`. It is `correct` if the bot checked what it says it checked and found what it says it found.
- A "Can't verify" whose reason says nothing of the delivery, such as `The second pass did not check the first verdict.`, is `not_useful`. Any other "Can't verify" is `correct` if each cause it names is true, such as a page behind a login. Its sources name a cause too, after `not verifiable`. There `needs TestNet, DevNet or MainNet` is false if the step can run on a LocalNet. Whether "Can't verify" agrees with you is your `checkable` mark of step 1.
- An evidence item: `{"id": "evidence:EC-01", "item": "EC-01", "kind": "evidence", "note": "", "text": "Release link: missing. The report does not link the release. Add a link to the release."}`. It is `correct` if the report, up to the cutoff, links no release, and `wrong` if it does. For a real item, its entry in `criteria/evidence-checklist.json` says what the report should contain and what does not count as missing.
- An evidence item that the bot did not decide: `{"id": "evidence:EC-G1", "item": "EC-G1", "kind": "evidence", "note": "", "text": "The evidence check did not decide these. The delivered version: not decided. The report links acme/widget at what may be a branch, and a branch can change. Name a release."}`. It is `correct` if the report, up to the cutoff, has such a link and names no release, and `wrong` if it names one.
- An evidence item that the bot found the report need not add: `{"id": "evidence:EC-12", "item": "EC-12", "kind": "evidence", "note": "", "text": "The evidence check found that the report need not add these. One hosted docs entry point: need not be added. The README is the docs entry point. Sources: [README.md says it runs](<https://example.test/readme>)."}`. It is `correct` if its reason is true and a source shows that the report gives the item, that it does not count as missing here, that nothing the milestone promises needs it or that the README's line on work still to come is about other work, and `wrong` if not.
- A gate: `{"id": "gate:G1", "item": "G1", "kind": "gate", "note": "", "text": "**Gate one**: Pass. The committee accepted the proposal."}`. It is `correct` if the committee accepted the proposal. A run with a cutoff runs no gates, so only the review of this grant's own milestone has gate lines.
- A code check: `{"id": "check:b882bf", "kind": "check", "note": "", "text": "Passed checks. **acme/widget.** LICENSE is in acme/widget at a1b2c3d4e5f6, and GitHub reads it as MIT. Sources: [acme/widget](<https://github.com/acme/widget/blob/a1b2c3d4e5f60718293a4b5c6d7e8f9012345678/LICENSE>). MS-LICENSE, a tool rule"}`. It is `correct` if the repository has that file at that commit and GitHub names that license for it. A short path such as `tests/live.rs` counts as found if a longer path in the repository ends with it. The bot opens links on the day of its run, not at the cutoff, so for `link opens` try the link as it is now.

## 6. Score

When every milestone has its step 1 and its step 2:

```
result/bin/dfreview eval score --runs runs --sheets sheets --out summary.json
```

The score stops, and says why, if a run's cutoff is not that of its step 1 or of the delivery comment in `eval/labels.json`, if a sheet changed after the reveal, or if two run folders are of the same issue.

What it prints:

- The first four lines are the held-out evaluation's figures: agreement per criterion, and the sent-back milestones caught. They are not the Milestone 1 score.
- `Milestone 1: <correct> of <total> correct`, and whether that meets the 85.0% bar. The total is every line of the milestones that count. A verdict line is correct when you judged it `correct` or `not_useful` and its verdict agrees with your step 1. Any other line is correct when you judged it `correct` or `not_useful`. A criterion that the bot gave no verdict counts as one wrong verdict line. The bar is met when `correct * 100 >= total * 85`. The two lines under it say the same of the verdict lines alone and of the other lines alone.
- `measurement: ...: enough for the Milestone 1 row`, or `not enough`, with each reason under it: the own milestone missing, too few milestones of other grants or with LocalNet steps, milestones that do not count and why, milestones without step 2, no draw yet. The teams make the draw (`eval/METHOD.md`, sections 3 to 5), and you can grade before it. When it is made, score again with `DFREVIEW_ROOT` set to the folder of a newer checkout, since the program reads `eval/heldout.json` as it was at the commit you built.

`summary.json` holds the same. Under `m1`, `barsDiverge` is `true` when the three readings disagree on the bar.

## This grant's own milestone

This is issue 1141, Milestone 1 of pull request 912. It is graded from the review that the bot posted on the issue, not from a measurement run. That review has no cutoff: judge the delivery as it stood when the bot reviewed it. Do not read the review before you finish step 1. It stands on the issue's page, so until then read the report alone, at `https://api.github.com/repos/canton-foundation/canton-dev-fund/issues/comments/<id>`. The id is the number at the end of the address under `delivery` in step 1. Find the run that wrote the review:

```
curl -s 'https://api.github.com/repos/canton-foundation/canton-dev-fund/issues/1141/comments?per_page=100' | grep -o 'lastRun\\":[0-9]*'
```

The number it prints is the run's id. Open the run's page, `https://github.com/canton-foundation/canton-dev-fund/actions/runs/<run id>`.

If the page shows the jobs `investigate` and `assess` as skipped, the review stopped because evidence was missing. It has no verdicts, and each criterion would count as one wrong verdict line. Ask a listed reviewer from outside both teams to comment `/verify` on the issue. That review goes past the stop. When it has ended, find its run in the same way.

Then download the run's artifacts, unpack them into `runs/1141` as in step 2, and go on from step 3.
