# The gates check — overview

This document explains, without technical detail, how the bot runs the
committee's **gates** on a milestone: the checks that ask where the milestone
stands in the Fund's own process, before any AI model is called. It covers
what happens *after* the data is gathered. How the issue, its comments, the
proposal and the delivery report are collected for the gates is in
[requirements-collection-gates.md](requirements-collection-gates.md). The gates
themselves, with every setting the committee can change, are listed in
[config/gates.yml](../config/gates.yml).

---

## Why the bot has gates

The bot reviews what a team delivered. But whether a milestone is ready for
the committee's vote also depends on things the team does not control: has
the champion looked at it, is a vote already running, is something it builds
on still unfinished? A reviewer opening the bot's comment wants to see those
answers next to the verdicts, without having to dig through the issue.

So before the model starts, the bot runs a short list of **gates**. Each one
answers one procedural question and reports what it found, with links to
what it read. The gates **never stop a review** and **never decide
anything**: they report, and people decide.

**No AI model is involved.** Each gate reads data from GitHub and decides by
fixed rules, with the patterns the gate list gives. They run in a step that
holds no model key, before any model is called, and the model's later passes
do not change what they found.

The list is the committee's, not the bot's. It lives in a file that the
committee changes by pull request, so it can rename columns, change which
vote state counts as a problem, or turn a check off, without touching code.

---

## A few words used below

| Word | Meaning |
|---|---|
| **Gate** | One procedural question about the milestone, such as "has the champion reviewed it?" |
| **Gate list** | The file `config/gates.yml`: which gates run, in which order, with their settings. |
| **Pass** | The gate found nothing for a reviewer to look at. |
| **Flag** | The gate found something a reviewer should look at. It is not a verdict on the delivery. |
| **Unknown** | The bot could not tell: a read from GitHub failed, a setting is wrong, or the facts are not there. |
| **Champion** | The committee member who sponsors the grant, and who reviews the evidence before a vote. |
| **Board** | The Fund's GitHub project board, whose Status column shows where each milestone stands. |
| **GitVote** | The app that runs the committee's votes inside the milestone's GitHub issue. |

---

## The steps at a glance

```
 1. Read the list    Which gates run, in which order, with which settings?
 2. Run each gate    Safely: no gate can crash the review or stop it.
 3. Champion         Has the champion looked at this delivery?
 4. Vote             What is the state of the GitVote vote?
 5. Dependencies     Is anything this milestone builds on still unfinished?
 6. Report           Put each result, with its sources, into the bot's comment.
```

Steps 3 to 5 are the three gates the bot knows today. They run in the order
the gate list gives, each independently of the others.

---

## 1  Reading the gate list

**Purpose:** The gates must run exactly as the committee wrote them, and a
mistake in the file must show up in the bot's comment rather than quietly
switch a gate off.

The bot reads `config/gates.yml` on every review. It holds a version number,
a `draft` mark (true while the committee has not confirmed the list), and the
gates in order, each with an id, an optional title and its settings.

| Situation | What the bot does |
|---|---|
| The file is fine | Runs every listed gate, in order |
| The file is missing or is not valid YAML | Reports a single **unknown** result, "The gate list could not be read", with the reason |
| A gate's id appears twice | The first runs; the second is **unknown**: "names … twice; only the first runs" |
| An id the bot has no gate for | **Unknown**, naming the ids the bot does know |
| A gate's settings are wrong (e.g. a broken pattern) | That gate is **unknown**: "its settings in the gate list are not valid" |
| A gate is not in the list | It does not run |

Every gate shows under the title the list gives it, or under its usual title
when the list gives none.

---

## 2  Running each gate, safely

**Purpose:** A gate reads live data from GitHub, and any read can fail. One
broken gate must not take the review down with it.

Each gate is run inside a safety net: if anything goes wrong while it reads
or decides, the bot records that gate as **unknown** with the error, and moves
on to the next one. A gate's result is always one of the three levels, a few
plain sentences saying what it found, and the links it read.

Two situations change what runs:

* **A measurement with a cutoff runs no gates.** The gates read the issue *as
  it is today*, so they cannot say how things stood when a past report was
  posted. The comment says so instead of showing results
  ([regression-evaluation-heldouts.md](regression-evaluation-heldouts.md),
  step 4).
* **The people lists could not be read.** The gates still run, with no listed
  reviewers, and a note says why. The same note appears when the list is
  empty, since then a champion the board names cannot be matched to a login.

---

## 3  Gate 1: the champion's endorsement

**Purpose:** Before a vote, the champion is expected to review the evidence.
The Fund keeps no record called "endorsement", so the bot looks for **signs**
of it.

There are two signs. The stronger one is on the board: the champion moved the
milestone into the "endorsed" column (by default **Ready for Vote**, whose
description says the champion reviewed the evidence) or into a later one. The
weaker one is a comment: the champion commented on the issue after the
delivery report was posted or last edited, with more than a bare command such
as `/verify`. The bot does not judge what that comment says.

The first rule that applies decides:

| # | Situation | Result |
|---|---|---|
| 1 | The bot does not know who the champion is | **Unknown** |
| 2 | The champion moved the milestone into the endorsed column, or on from it | **Pass** — names who and when |
| 3 | The champion commented after the report's last change | **Pass** — "the bot does not judge what the comment says" |
| 4 | The board shows the endorsed column, but someone else moved it there | **Flag** — names who moved it |
| 5 | There is no delivery report to compare comments with | **Unknown** — says what the board shows |
| 6 | Otherwise: no sign of the champion at all | **Flag** |

When the champion is also in the grantee set (the team reviewing its own
work), the result says so. When the board could not be read, the gate goes by
comments only and says that too: reading the board needs access that a token
may lack.

---

## 4  Gate 2: the GitVote vote

**Purpose:** The committee votes in the milestone's issue through GitVote.
Reviewers want to know at a glance whether a vote is open, how the last one
ended, and whether something about it looks wrong.

GitVote leaves two traces: comments it posts (`## Vote created`, then status
updates, then `## Vote closed` or `## Vote cancelled`), and `gitvote/…`
labels on the issue. The bot reads the **state of the last vote** from the
comments, and falls back to the labels when it has no comments to read. From
the "Vote created" comment it also reads who opened the vote, how long it runs
and its pass threshold, since those terms changed over time; from the latest
status or closing comment it reads the share in favor.

The gate only **reports** the state. Which state counts as a flag is the
committee's call, set in the gate list:

| State of the last vote | Level (as set today) |
|---|---|
| No vote | **Pass** |
| Open | **Flag** |
| Passed | **Pass** |
| Did not pass | **Flag** |
| Closed, result unreadable | **Unknown** |
| Cancelled | **Pass** |

On top of that, the list names **extra conditions**, each of which turns the
result into a flag:

| Condition | Flags when |
|---|---|
| `opened_before_delivery_report` | the vote was opened before the report's last change |
| `labels_disagree_with_comments` | the labels say one state and the vote comments another |
| `open_on_proposal_pr` | a vote is open on the proposal's own pull request |

A condition the bot does not recognise makes the gate **unknown** and is named,
so a typo cannot silently switch a check off. A condition it could not read
(for example, the proposal PR's labels) makes it **unknown** too, unless the
gate already flags.

---

## 5  Gate 3: unmerged or unaccepted dependencies

**Purpose:** A milestone often builds on something else: its own proposal
being approved, an earlier milestone, or a pull request in another project.
If one of those is still unfinished, the milestone may not be ready, whatever
its report says.

This gate is five small **checks**, each for one kind of dependency seen on
real milestone issues. The gate flags when any check flags, is unknown when
one is unknown (and none flags), and passes otherwise. Its sentences join what
each check found.

| Check | Pass | Flag | Unknown |
|---|---|---|---|
| **Proposal PR** | The proposal's PR is merged | It is not merged | The proposal is not known |
| **Open amendments** | No open PR of the Fund changes the proposal's file | An open PR does, so the milestone's words may change | The list of open PRs, or a PR's full list of files, could not be read |
| **Prior milestones** | Every earlier milestone this one names shows acceptance (an accepted label, or its issue closed) — or it names none | One of them is still open with no such sign | One could not be found or looked up |
| **Blocked by** | No open GitHub "blocked by" link | An open issue blocks this one | The links could not be read |
| **Linked PRs** | Every PR it depends on is merged | One is not merged | One could not be read |

A few rules keep the checks honest:

* **Prior milestones** are found in the milestone's section of the proposal
  and in the issue body, by phrases such as "after acceptance of Milestone 2"
  or "Prior milestone: #123". Lines about payment are skipped, since they name
  milestones without depending on them. The issue's own milestone and later
  ones are ignored. One named by number is matched against the other milestone
  issues of the same proposal. At most 20 are looked up.
* **Linked PRs** are the pull requests that a criterion, or a line of the
  delivery report, links *while talking about merging or upstream work*. When
  the milestone's section of the proposal was not found, every linked PR
  counts, since the bot cannot tell which ones matter. A PR that the report
  itself calls closed is not counted against the milestone, and the result says
  so. At most 30 are read.

**Complete examples:**

| What the bot finds | Result |
|---|---|
| Proposal merged, no open amendments, no prior milestones named, no blockers, no linked PRs | **Pass** |
| The criteria say "merged upstream in [PR]" and that PR is still open | **Flag** — names the PR |
| "Upon completion of Milestone 1", and Milestone 1's issue is open with no accepted label | **Flag** — quotes the line |
| An open PR in the Fund repository edits the proposal's file | **Flag** — the milestone's words may change |
| The Fund's open PRs could not be listed | **Unknown** for that check; the gate flags if another check does |

---

## 6  Reporting the results

**Purpose:** The gates exist for the reader of the bot's comment.

The results go into `checks.json` and become the **Gates** section of the
comment: one line per gate, with its title, its level, its sentences and links
to what it read. The section opens by saying that the gates show where the
milestone stands in the committee's process and that no gate stops the review.
The grader's sheet in the evaluation shows the gates in the same words.

What the gates **do not** do:

* They do not stop the review or hold it back. Only the evidence checklist can
  stop a review.
* They do not change the board, post a GitVote command, react to a vote or set
  a label. They only read.
* They do not count as a change of the report. When only a gate's answer
  changes, the daily pass starts no new review.

---

## Pitfalls worth knowing

* **The endorsement is inferred.** No field records it, so the gate reads
  board moves and comments. A champion who reviewed the evidence but neither
  moved the card nor commented shows as a flag. Any comment counts, even an
  objection, since the gate does not read what it says. And a board move counts
  even if it came before the report's last edit, while a comment must come
  after it. The committee is asked about all of this
  (`docs/committee-questions-m1.md`, question 1).
* **Today's issue.** The gates always read the issue as it is now. That is why
  past-dated measurements skip them.
* **The board needs access.** Without permission to read Projects, the
  champion gate falls back to comments, and says so.
* **Caps.** At most 20 prior milestones, 30 linked PRs and 300 open PRs of the
  Fund are read, and three pages of "blocked by" links. Past the first three,
  the check is unknown rather than passing (or flags, if something it did read
  is unfinished).
* **Patterns are the committee's.** What counts as a prior milestone, a linked
  PR or a vote's terms is written as regular expressions in the gate list. A
  pattern that stops matching (for example, because GitVote rewords its
  comments) makes the gate see less, not fail.
* **The list is still a draft.** `config/gates.yml` is marked `draft: true`
  until the committee confirms it.

---

## Reading the code

The code follows one shape: **a small IO layer reads from GitHub, and a pure
function decides.** Each gate's decision can be tested on facts alone.

| Files (under `src/Dfreview/`) | Responsible for |
|---|---|
| `Job/Gates.hs` | The entry point: skips everything under a cutoff, reads the people lists, and calls the runner |
| `Gates.hs` | Steps 1–2: reading the list, running each gate safely, and gathering what each gate reads |
| `Gates/Config.hs` | Parsing `config/gates.yml`, the known gate ids and their default titles |
| `Gates/Champion.hs` | Step 3: the champion's signs and the six rules |
| `Gates/Vote.hs`, `Gates/Vote/Read.hs`, `Gates/Vote/Settings.hs`, `Gates/Vote/Types.hs` | Step 4: reading GitVote's comments and labels, the level table and the extra conditions |
| `Gates/Deps.hs`, `Gates/Deps/Find.hs`, `Gates/Deps/Settings.hs`, `Gates/Deps/Types.hs` | Step 5: the five checks, and finding prior milestones and linked PRs in the text |
| `Gates/Facts.hs` | The reads from GitHub the gates need: open PRs, prior milestones, "blocked by" links, linked PRs, the proposal PR's labels |
| `writer/src/Dfreview/Board/GitHub.hs` (`readForGates`) | Reading the board for the champion gate when no earlier job did |
| `Types/Gate.hs` | The result: level, sentences and links |
| `Post/Render/Gates.hs` | Step 6: the Gates section of the comment |

Each module has a spec of the same name under `test/Dfreview/Gates/`, and
`test/Dfreview/GatesSpec.hs` covers the runner.
