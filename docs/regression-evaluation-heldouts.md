# The held-out evaluation — overview

This document explains, without technical detail, how the bot is tested on
past milestones, so that we can tell whether a change to the bot makes it
better or worse. The technical version, with the code, files and known
problems, is in [heldout-eval-detailed.md](heldout-eval-detailed.md). The
method itself, the rules the proposal says are published at grant start, is
[eval/METHOD.md](../eval/METHOD.md). The grader's instructions are
[eval/GRADER.md](../eval/GRADER.md).

---

## Why the bot needs an exam

The bot reviews milestone deliveries. Its behaviour depends on its
*instructions*: the prompts it is given, the background knowledge it reads,
the checklist of what reviewers usually ask for, and the AI model behind it.
The teams keep improving these instructions. Each change might help, or it
might quietly make the bot worse on milestones nobody happened to look at.

So the bot sits an **exam**: 20 past milestones where we already know how the
real reviewers judged them. After every change to the instructions or the
model, the bot takes the exam again. If its score drops too much, the change
is not merged.

An exam only means something if the student has never seen the questions.
That is why the 20 milestones are **held out**. They are picked at random,
fixed in advance, and kept away from everything the bot learns from. Most of
the steps below exist to protect that one property.

The grant proposal states the commitment:

> They will hold out 20 past milestones at random as an eval. […] Later updates
> to the notes and the checklist never use the held-out 20. On each past
> milestone, the bot sees the issue only up to the team's delivery comment. The
> eval reports agreement per criterion and the share of sent-back milestones the
> bot catches. It reruns on every change to the bot's instructions or model.

---

## A few words used below

| Word | Meaning |
|---|---|
| **Milestone** | One step of a funded grant. A team delivers it by posting a *delivery report* in the milestone's GitHub issue. |
| **Accepted** | The reviewers accepted the delivery as it was. |
| **Sent back** | The reviewers found problems and asked the team to fix them before accepting. |
| **Criterion** | One thing the approved proposal says the milestone must deliver or meet. |
| **Verdict** | The bot's answer for a criterion: *met*, *partly met*, *not met*, or *can't verify*. It gives a *heads-up* instead where a person's quality judgement is needed. |
| **Grader** | A person from outside both teams who decides what the right answers were. |
| **Held-out 20** | The 20 past milestones that make up the exam. |

---

## The eight steps at a glance

```
 1. Pool        Which past milestones are allowed on the exam?
 2. Draw        Pick 20 of them at random, in a way nobody can rig.
 3. Guard       Make sure those 20 never leak into what the bot learns from.
 4. Run         Let the bot review each one, seeing only what existed at the time.
 5. Blind sheet The grader writes down the right answers, without seeing the bot's.
 6. Reveal      Only then is the grader shown the bot's answers.
 7. Score       Compare the bot's answers with the grader's.
 8. Gate        Refuse a change that makes the score drop too much.
```

Steps 1 to 3 happen **once**, when the exam is set. Steps 4 to 7 happen
**every time the bot is re-examined**. Steps 5 and 6 happen only once per
milestone, because the grader's answers are reused. Step 8 runs automatically
on every proposed change.

---

## 1  The pool: which milestones may be on the exam

**Purpose:** Before picking the 20, we need the list of milestones that are
*allowed* to be picked. A milestone that the teams have already studied,
discussed or tested the bot on cannot be a fair exam question, because the bot
has, in effect, already seen the answer.

The starting point is a list of every past milestone issue of the Fund: 125 as
of 28 October 2026. Each was labelled by hand as accepted or sent back, with
how sure the labeller was. A second list records every milestone the teams have
already used, and why. That list only ever grows: once a milestone has taught
the bot something, it stays excluded for good.

A milestone is **left out** of the pool when:

| Reason | Example |
|---|---|
| It is one of the two teams' own milestones | A milestone of Obsidian's or FTP's grants, or one a team member is named on |
| The teams already used it | It is cited in the bot's background notes, or the bot was tried on it during development |
| Another issue for the **same** milestone was used | A monthly report of the same milestone was studied, so its twin is off-limits too |
| It is not a normal project milestone | A maintenance report, or an issue that is not a milestone at all |
| Nobody could tell whether it was accepted or sent back | It was closed without a clear outcome |
| The label is uncertain | The labeller was only moderately sure |
| There is no delivery report | Nothing to review |

Everything that survives goes into one of two groups: **accepted** and
**sent back**. They are kept apart because the exam measures two things.
Accepted milestones show whether the bot agrees with the reviewers. Sent-back
milestones show whether the bot spots real problems.

---

## 2  The draw: picking 20, fairly

**Purpose:** The 20 must be picked so that nobody, including the two teams, can
influence or predict which milestones are chosen.

**How many of each group:** the draw takes every eligible sent-back milestone,
up to 10, and fills the rest of the 20 with accepted ones. Sent-back milestones
are rarer and more informative, so the exam takes as many as it can.

**Where the randomness comes from:** a public "randomness beacon", a service run
by independent organisations that publishes a fresh random number every few
seconds, which nobody can know in advance. The draw uses the number published
**one day after** the grant's proposal was approved. Before that moment the
number did not exist, so nobody could have chosen milestones to suit it. Anyone
can look up the same number later and repeat the draw to check it.

The number is read from two independent providers, and both must agree.

**How the 20 are chosen:** each eligible milestone gets a score computed from
the random number and its issue number, like shuffling a deck with a known
seed. The milestones at the top of the shuffled list are held out. The rest of
the order is kept, so that if one held-out milestone later turns out to be
unusable, the next one in line replaces it.

---

## 3  The guard: keeping the exam questions out of the study notes

**Purpose:** Once the 20 are known, nothing about them may ever be written into
what the bot learns from. Otherwise the bot would score well on those 20
without actually becoming better at reviewing.

Here is how a leak could happen with good intentions. The bot gets one held-out
milestone wrong. Someone reads what the reviewers said, and adds a helpful line
to the bot's notes: "reviewers expect X on this kind of milestone (see issue
250)". The bot now passes that question, its score goes up, and the score no
longer tells us how it does on milestones it has never seen.

The guard is an automatic check that runs on every proposed change. It looks
through everything the bot learns from (its prompts, background notes,
checklist and settings) and fails if the number of any held-out milestone
appears anywhere.

| Text found in the bot's notes | Guard result (if issue 250 is held out) |
|---|---|
| "see #250 for details" | ❌ fails |
| a link to …/issues/250 | ❌ fails |
| "a budget of 250 dollars" | ❌ fails, even though it is not about the issue (a harmless false alarm) |
| "see #554" | ✅ passes, since 554 is not held out |

It deliberately errs on the side of false alarms. Rewording a sentence costs
nothing; an undetected leak quietly spoils the whole exam.

**Also:** while it reviews, the bot cannot open the pages of its own
repository, whose `eval` folder records how past milestones were judged. The
exception is a milestone whose delivery *is* the bot's repository, or a page
whose whole address the milestone itself gives. A fork of the bot's repository
opens like any other.

**What it cannot catch:** a lesson written *without* the issue number, or what
a person remembers. For that, the method relies on a rule: whoever reads the
reviews of a held-out milestone must not tune the bot on it.

---

## 4  The run: reviewing a milestone as it was at the time

**Purpose:** The bot must review each held-out milestone **as it stood the
moment the team posted its delivery report**, before any reviewer replied.
Otherwise the reviewers' later comments would give the answer away.

So each run is a normal review with the clock turned back:

| The bot sees | The bot does not see |
|---|---|
| The issue's title and description as they were then | Anything changed afterwards |
| Comments up to and including the delivery report | Reviewers' replies and later comments |
| The proposal as it was approved by then | Later amendments to the proposal |
| The code the team had delivered by then | Code pushed afterwards |

If a comment was edited after the delivery, the bot reads the version from that
moment. If that old version can't be recovered, the comment is left out rather
than shown as it is today.

A measurement run also behaves differently from a real review:

* It **posts nothing** and changes nothing on GitHub.
* It **never stops early**. A normal review pauses when evidence is missing; an
  exam run answers every criterion, so every answer can be scored.
* If it finds **no delivery report**, it still answers every criterion, but
  never with "not met": with nothing delivered to judge, it says "can't verify"
  and gives that reason.
* It **skips the gates** (champion endorsement, open votes and so on), because
  those can only be checked against the issue as it is today. Strictly, this
  holds for a run with a cutoff, which every exam run has; a measurement run
  without one (as can be used for Milestone 1) runs them.

**What can't be turned back:** web pages, package registries and repositories
that the report links to are read as they are *today*. So is any other
repository on GitHub, which the bot may open to look for where the work would
stand. A page that has disappeared since then can turn a past "met" into
"can't verify", and a page that changed can show what came after the delivery,
without anything being wrong with the bot.

---

## 5  The blind sheet: the grader answers first

**Purpose:** We need the *right* answers to compare the bot with, and they
must not be influenced by what the bot said. So the grader writes their answers
**before** seeing anything of the bot's.

For each milestone the grader receives a sheet with:

* the criteria, as the bot read them from the proposal;
* the links in the delivery report;
* when the delivery was posted.

It contains **none** of the bot's verdicts, checks or notes.

For each criterion the grader records:

| Question | Why it matters |
|---|---|
| Your own verdict: met, partly met, not met, or can't tell | The answer the bot is compared with |
| Could a bot have checked this at all? | If not, the bot is right to say "can't verify" |
| Does it need a quality judgement (e.g. "the docs are clear" or "complete")? A missing document or part needs none | If so, the bot is right to give a heads-up instead of a verdict |

If the bot missed a criterion, the grader adds it. For a sent-back milestone,
the grader also lists the **problems the reviewers raised**, so that we can
check later whether the bot caught them.

---

## 6  The reveal: proving the grader answered first

**Purpose:** To show anyone, later, that the grader's answers were fixed
**before** they saw the bot's, and were not adjusted afterwards.

It works like a sealed envelope:

1. When the sheet is complete, the tool produces a **fingerprint** of it: a
   short code that changes completely if even one answer changes. A random
   ingredient is mixed in, so nobody can guess the answers back from it.
2. The grader **posts the fingerprint publicly** in a GitHub comment. The
   comment carries a date, so it proves the answers existed at that moment.
3. Only then does the tool show the grader the bot's output, line by line. It
   refuses to do so if the fingerprint was not posted, or if the comment is not
   older than the reveal itself.
4. The grader marks each of the bot's lines as **correct**, **wrong**, or
   **not useful**. This second round is needed only for the Milestone 1
   measurement described below.

When the scores are computed, the fingerprints are checked again. If the
grader's first answers, or the bot's lines, were changed after the reveal, the
score is refused.

---

## 7  The score: how well did the bot do?

**Purpose:** Turn the comparison into a few numbers that can be tracked over
time.

**Agreement per criterion.** For every criterion, the bot *agrees* with the
grader when:

| The bot said | It counts as agreeing when |
|---|---|
| met / partly met / not met | the grader gave the same verdict |
| can't verify | the grader said a bot could not have checked it |
| heads-up | the grader said it needs a quality judgement |
| nothing | never; skipping a criterion is always a miss |

**Sent-back milestones caught.** A sent-back milestone counts as *caught* when
the bot raised **at least one** of the problems the reviewers raised. That could
be a "not met" or "partly met" on the right criterion, or the evidence check
noting that the relevant item is missing. A "met" never catches anything.

**The overall figure.** The accepted and sent-back groups are scored separately
and then combined, each weighted by its size in the pool. This keeps the two
kinds of milestone in proportion.

**The Milestone 1 measurement.** The same scoring is also used for a different
purpose: the grant's first milestone requires the grader to find **at least
85%** of the bot's lines correct. That covers this grant's own delivery and at
least 10 milestones of *other* grants, outside the held-out 20, at least 3 of
which need a local Canton network that the bot ran itself. That measurement
uses the second round of the reveal, where every line of the bot's report is
judged.

Some runs never count toward it, and the score says which and why:

* a held-out milestone, or one of the two teams' own milestones other than
  this grant's;
* a run that staff of either team started, or whose start does not record who
  started it;
* a second issue of a milestone that already counts (one issue per milestone).

The Milestone 2 measurement (at least 90% on the first of two runs, and how
often the two runs agree) is **not built yet**.

---

## 8  The gate: refusing changes that make things worse

**Purpose:** This is the point of the whole exercise. A change to the bot's
instructions or model may only be merged if it does not make the bot noticeably
worse on the exam.

The first fully graded exam sets the **baseline**: the score every later
version is compared with. On every proposed change, an automatic check asks:

1. **Does this change touch the bot's instructions or model?** Fixing a typo in
   unrelated code doesn't need a new exam; changing a prompt or switching the
   model does.
2. If it does, the change must come with a **fresh score** on the same 20
   milestones. Nobody runs the exam automatically: a person reviews the 20
   milestones with the changed bot (20 measurement runs, at the model's cost),
   scores them with the sheets the grader already filled in, and commits the
   result with the change.
3. The change is **refused** if, compared with the baseline:
   * agreement fell by **more than 5 percentage points**, or
   * the bot caught **2 or more fewer** sent-back milestones.

The margin exists because the AI model does not answer identically every time:
two runs of an unchanged bot can differ slightly, and normal variation should
not block a change. The two numbers are kept in the bot's settings
(`config/limits.json`), and the method explains them.

---

## Calibration and the `/wrong` marks: what the exam protects

The teams improve the bot by **calibrating** it: they read what reviewers said
on past milestones, and what people mark as wrong in the bot's own reports
(by commenting `/wrong <id> [reason]` in an issue), and change the bot's
instructions to match. The rules are in
[docs/calibration.md](calibration.md). Three of them keep the exam honest:

* **Record before you read.** Before reading the reviews of a past milestone,
  or trying the bot on it, the milestone is added to the list of used ones.
  That is what makes the pool shrink, and why a used milestone can never be
  drawn.
* **Never from the 20.** Nothing used for calibration may come from a
  held-out milestone or its twin. The command that collects `/wrong` marks
  refuses one, and the guard watches the calibration notes too.
* **People, not prompts.** Reviewer comments and marks are read by people;
  they are never pasted into what the bot reads.

---

## Pitfalls worth knowing

What the score can and cannot tell you:

* **The gate trusts the score the change brings.** It checks that a score is
  there and compares it with the baseline. It cannot tell whether that score
  was really made with this change; the person reviewing the change checks
  that.
* **Only some files trigger a new exam.** A change to the prompts, the
  background notes, the checklist, most settings or the code of the AI passes
  does. Other code can also change the bot's answers and does not.
* **The exam's weights move.** The accepted and sent-back groups are weighted by
  their size in today's pool, which shrinks as the teams use milestones. A
  later score can then stop comparing with the baseline, and the gate refuses
  it until the two agree again.
* **One broken run stops the scoring.** If the bot fails on one of the 20, the
  whole score is refused, rather than counting that milestone as missed.
* **Today's web.** Pages and registries linked from old reports are read as
  they are now (see step 4), so a score can drop without the bot changing.
* **The guard only sees numbers.** It cannot catch a lesson written without the
  issue number (see step 3).

---

## Where things stand today

All eight steps are built and tested, but **the exam has not been set yet**,
because there are not enough eligible milestones to pick 20.

| | Milestones |
|---|---|
| Past milestones on the list | 125 |
| Already used by the teams, so excluded | 105 |
| Excluded for other reasons (no clear outcome, uncertain label, no delivery report) | 4 |
| **Eligible** | **16**: 15 accepted, 1 sent back |

With only 1 sent-back milestone, the exam needs 19 accepted ones, and only 15
are eligible. The draw therefore refuses, and everything after it waits:

* the guard has no numbers to protect, so it always passes;
* there is no exam to run, so there is no baseline;
* without a baseline, the gate has nothing to compare with, so it always passes.

The pool only shrinks over time, because every milestone the teams use for
development leaves it for good. The way forward is a decision for the teams and
the committee. The options are:

* add the milestones closed since 28 October 2026 to the list, and draw
  promptly before they are used too. On 30 December 2026, 31 open milestones
  went on the used list for tests, so any of them that has closed since stays
  excluded;
* accept less certain labels for sent-back milestones;
* agree to hold out fewer than 20.

The Milestone 1 measurement does not depend on the draw and can go ahead in
the meantime.

---

## Reading the code

Every step is a subcommand of `dfreview eval`, and the code follows the same
shape throughout: **one IO function per command reads the files, calls a pure
function that decides, and prints or writes the result.** Start with
`src/Dfreview/Eval/Commands.hs`: each `run…` function there is one step, and
the pure modules it calls are where the rules live. Every pure module has a
spec of the same name under `test/Dfreview/Eval/`, which is the quickest way
to see a rule with examples.

| Files (under `src/Dfreview/`) | Responsible for |
|---|---|
| `Eval/Frame.hs`, `Eval/Ledger.hs` | The two hand-kept lists: every past milestone with its label (`eval/labels.json`), and every milestone the teams used, with why (`eval/exclusions.json`) |
| `Eval/Draw/Plan.hs`, `Eval/Draw/Pool.hs` | Steps 1–2: the rules of the exam (20, up to 10 sent back, only sure labels) and which milestones survive them |
| `Eval/Beacon.hs`, `Eval/Draw.hs` | Step 2: reading the public random number from two providers, and shuffling and picking the 20 with it |
| `Eval/Guard.hs` | Step 3: finding a held-out number in the bot's notes |
| `Agent/Tools/Read.hs` (`pageRefusal`) | Step 3: keeping the bot out of its own repository while it reviews |
| `AsOf.hs`, `Spec/Proposal.hs`, and the `--mode measure` branches in `Trigger`, `Job/Gates.hs`, `Evidence/Decide.hs`, `Job/Verify.hs`, `Post/Input.hs` and the writer, and `Verify/Verdicts.hs` (no "not met" without a report) | Step 4: turning the clock back, and making a measurement run post nothing, never stop and skip the gates |
| `Eval/Run.hs` | Reading what a measurement run left in its folder |
| `Eval/Sheet.hs`, `Eval/Sheet/Publication.hs`, `Eval/Sheet/Reveal.hs` | Steps 5–6: the blind sheet, the public fingerprint, and the reveal of the bot's lines |
| `Eval/Outcome.hs`, `Eval/Score.hs`, `Eval/Score/M1.hs`, `Eval/Composition.hs` | Step 7: when a verdict agrees, when a sent-back milestone is caught, the weighted figures, and the Milestone 1 measurement and what it counts |
| `Eval/Gate.hs` | Step 8: which changes need a new exam, and whether a score passes |
| `Eval/Cli.hs`, `app/dfreview/Main.hs` | The command line |
| `Marks/Issue.hs` | Collecting `/wrong` marks, refusing a held-out milestone |

The CI workflow `.github/workflows/ci.yml` runs the guard and the gate on every
pull request.
