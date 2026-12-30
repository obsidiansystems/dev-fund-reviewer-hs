# Parsing rules for requirements collection — overview

This document gives an overview of how the bot identifies the requirements used
by both the **gates** step and the **checks** step. The same collection pipeline
feeds both: the gates step uses the criteria to decide whether a milestone
qualifies for acceptance, and the checks step uses them to verify the supporting
evidence.

The bot works through five steps in order: reading the milestone number from the
issue title, finding the proposal PR, selecting the proposal file, navigating to
the right section of the proposal, and reading the criteria out of that section.

---

## 1  Reading the milestone from the issue title

**Purpose:** Every subsequent step depends on knowing which milestone number is
under review. The issue title is the primary source for this — it is the only
field the Fund consistently uses to name the milestone being submitted for a
gate review.

Before scanning for a milestone number, the bot strips Markdown formatting from
the title and looks first at the text after any PR reference (`#N`), since the
proposal's own title may also contain a "Milestone" of its own. It searches the
remaining text last.

The milestone number is used in section 4 to locate the right section inside the
proposal, and in sections 6 and 8 to filter criteria from the proposal-wide
acceptance section.

**Complete issue title examples:**

| Issue title | Milestone read |
|---|---|
| `Proposal #42: Milestone 3 — SDK Integration` | Milestone 3 |
| `SDK M2 delivery (#12)` | Milestone 2 |
| `Canton Fund Phase 2a: Testing` | Phase 2a |
| `Milestone 2 and 3: APIs` | Milestones 2 and 3 |
| `mileston 2: core library` | Milestone 2 (typo accepted) |

| Issue title | Why no milestone is read |
|---|---|
| `SDK integration complete` | no milestone word or number reference |
| `Milestone progress update` | has "milestone" but no number follows |
| `M2M architecture` | second `M` immediately after the number breaks the short-form rule |
| `Phase of initial delivery` | "Phase" not followed by a number |

---

## 2  Finding the proposal PR

**Purpose:** The proposal PR is where the grantee's approved specification lives
as a file on GitHub. The bot needs the PR number to fetch that file. Without it,
there is no proposal to read and the criteria fall back to whatever is written in
the issue body itself.

The bot looks for proposal PR numbers in two places: the issue title and the
issue body. Text inside code blocks and HTML comments in the body is excluded
before the search. Up to three PR numbers are collected and tried in order; the
first one whose proposal file contains the right milestone section wins (see
sections 3 and 4).

When no PR holds the milestone's section, the criteria come from the issue body,
but the bot still keeps the merged proposal of the first PR: it is what says who
the grantee, the champion and the organization are. A proposal that is not
merged is not kept, and neither is one from a PR that holds several proposals,
since nothing says which one is the grant's.

**Complete examples — issue title:**

| Issue title | PR numbers found |
|---|---|
| `Proposal #42: Milestone 3` | #42 |
| `My SDK (#7 and #12)` | #7, #12 |
| `Milestone 2 deliveries` | none (no hash-prefixed number) |

**Complete examples — issue body (visible text only, code blocks excluded):**

| Body text | PR numbers found |
|---|---|
| `See canton-dev-fund/pull/42 for the proposal` | #42 |
| `Proposal: canton-dev-fund/issues/100` | #100 |
| `See other-repo/pull/42` | none (wrong repository name) |
| `` `canton-dev-fund/pull/42` `` | none (inside inline code — excluded before matching) |

---

## 3  Selecting the proposal file from the PR

**Purpose:** A PR can touch many files — CI configuration, scripts, readme
updates, and so on. The bot needs to identify which changed file is the actual
proposal document so it can parse it in sections 4 and 5. Only one file per PR
is expected to hold the milestone criteria.

Two rules filter the list of files a PR changes: a file must be a Markdown file
inside `proposals/` or `rfps/`, and it must not be a template or readme.

**Complete file path examples:**

| File path | Selected as proposal? |
|---|---|
| `proposals/my-proposal.md` | Yes |
| `rfps/grant-123.md` | Yes |
| `proposals/subdir/file.md` | Yes |
| `docs/proposal.md` | No — wrong top-level directory |
| `proposals/file.txt` | No — not a Markdown file |
| `proposals/_template.md` | No — template file excluded |
| `proposals/readme.md` | No — readme file excluded |

---

## 4  Finding the milestone's section in the proposal

**Purpose:** A proposal file covers all milestones of a grant, so it contains
many sections — one per milestone, plus background, team, budget, and so on. The
bot must locate the section that belongs specifically to the milestone under
review before reading any criteria. Reading the wrong section would surface
criteria from a different milestone.

The bot scans headings, bold lines, and table rows in the proposal file. It
recognises the fixed heading format generated by the Fund's GitHub milestone
tracker, as well as the many looser formats authors use by hand. Amendment or
replacement sections can supersede an earlier section for the same milestone.

A few less common layouts are read too:

- **A `#` column** — a table that numbers its milestones in a column of its own.
- **A numbered list** — under words such as "the following four milestones:",
  each item is a milestone and what is nested under it is its content. This is
  used only when nothing else in the proposal names a milestone, and an item
  with nothing under it is skipped.
- **Quotes** — a milestone quoted with `>`, as an amendment quotes the text it
  changes. If the proposal also writes the milestone itself, its own text wins;
  a quote under an amendment heading counts as the new text when the amendment
  writes none.

Note: this step finds the *per-milestone section* inside the proposal. The
separate proposal-wide "Acceptance Criteria" section — where criteria for all
milestones are grouped together — is handled in section 6.

**Complete line examples (from a proposal document):**

| Line | Identified as milestone section? |
|---|---|
| `### Milestone 2: SDK Integration` | Yes — Milestone 2 (tracker heading) |
| `## **Milestone 3** — Build` | Yes — Milestone 3 |
| `**Phase 1:** Design` (bold line) | Yes — Phase 1 |
| `2: SDK` (milestone cell of a table that also has a criteria column) | Yes — Milestone 2 |
| `\| 2 \| SDK \| ... \|` (under a `#` column) | Yes — Milestone 2 |
| `1. **Wallet**` (numbered list under "the following milestones:") | Yes — Milestone 1 |
| `> ### Milestone 2: SDK` (quoted) | Yes — Milestone 2, unless the proposal also writes it itself |
| `## Replacement Milestone 3: Updated goals` | Yes — replaces Milestone 3 |
| `# Milestone 2: Title` | Yes — not a tracker heading, but read as an ordinary heading |
| `### MILESTONE 2: Title` | Yes — not a tracker heading, but read as an ordinary heading |
| `**Phase 1 deliverables**` (bold line) | No — no separator (`:`, `.`, `-`, `(`) after the number |
| `## Introduction` | No — no milestone keyword or number |
| `### Milestone: Title` | No — no number after the keyword |

---

## 5  Reading deliverables and acceptance criteria

**Purpose:** Once the bot is inside the right milestone section (found in step
4), it extracts the actual criteria — the things the grantee must deliver and the
conditions that must be met for the milestone to be accepted. These become the
checklist that reviewers work through during the gate.

The bot classifies each line as a deliverable, an acceptance criterion, or
neither. Labels like "Deliverables:" and "Acceptance Criteria:" open the
respective lists; labels like "Timeline:" or "Payment:" signal the end of the
criteria and close any open list. Process sentences (boilerplate about how the
Fund reviews submissions) are filtered out in section 7.

This step reads criteria *from inside the milestone's own section*. Criteria
written in a separate proposal-wide acceptance section are handled in section 6.

The label above a list decides its kind, not the words of its items. Some
proposals label only their acceptance criteria and put what they deliver under
titles of their own, such as `**Contracts Library:**`; there the lists under
those titles are read as the deliverables. A list about payment, risks or what is
out of scope stays out, and so does a list right under the milestone's heading,
which holds the milestone's own parts, such as its scope.

An item counts only if it names something: one short word such as `SDK` is
enough, but `N/A`, `TBD`, `None` or a bare field name such as
`Estimated Delivery` is not.

**Complete line examples (from a proposal milestone section):**

| Line | Read as |
|---|---|
| `- Publish the SDK on crates.io` (under a Deliverables label) | deliverable |
| `- Test coverage exceeds 80%` (under an Acceptance Criteria label) | acceptance criterion |
| `- A vault with two owners` (under `**Contracts Library:**`, where no label names deliverables) | deliverable |
| `- SDK` | deliverable — one word is enough |
| `- N/A`, `- TBD`, `- Estimated Delivery` | skipped — names nothing |
| `- **Out of scope:** a mobile app` | skipped — also "Non-goals" and "Depends on"; the list goes on after it |
| `**Deliverables:** SDK, documentation` | opens a deliverables list |
| `**Acceptance Criteria:** all CI checks pass` | opens an acceptance criteria list |
| `Success Criteria: users can install via npm` | opens an acceptance criteria list |
| `**Timeline:** 3 months` | closes any open list |
| `**Payment:** 50,000 CC` | closes any open list |
| `The Tech & Ops Committee will review this milestone.` | skipped — Fund process sentence (see section 7) |

---

## 6  Proposal-wide acceptance section

**Purpose:** Some proposals do not list acceptance criteria inside each
milestone's own section. Instead they have a single "Acceptance Criteria" heading
at the proposal level, with entries for each milestone grouped under bold
sub-headings like `**Milestone 2:**`. The bot handles this layout separately so
that criteria written this way are not missed.

The bold sub-headings (`**Milestone 2:**`, `**M1:**`, etc.) act as structural
containers that explicitly assign the entries beneath them to a specific
milestone. This is distinct from section 8, which handles criteria that
*mention* a milestone in their own text rather than being labelled by a heading
above them.

Words on *every* milestone can also act as a container:

- **A lead sentence ending in a colon** — "The committee will evaluate each
  milestone based on:" followed by titled parts (`**Code Quality:**` and its
  list) makes each part apply to every milestone. It holds until the next
  heading, or until a part whose title names a milestone the sentence does not
  cover (`**Adoption (Milestone 2):**`).
- **"…the following."** — a paragraph whose first sentence speaks of each
  milestone and ends in "the following" sets the sentences after it for every
  milestone.

In a proposal with no headings below its title, bold lines such as
`**Acceptance Criteria**` are taken for headings, so the section is still found.

**Complete line examples (from a proposal-wide acceptance section):**

| Line | Assigned to |
|---|---|
| `**Milestone 2:** The SDK is published on crates.io` | Milestone 2 — explicit bold label |
| `**M1 (keys repository):** test coverage > 80%` | Milestone 1 — explicit bold label |
| `- Code is open-sourced under MIT` | all milestones — no label, so scope is inferred (see section 8) |
| `- Every call has a test` (under `**Code Quality:**`, after "each milestone based on:") | every milestone — the lead sentence covers it |
| `- Two teams use it` (under `**Adoption (Milestone 2):**`) | Milestone 2 only — its title narrows the lead |
| `**Acceptance Criteria:**` | section heading — not a criterion |

---

## 7  Filtering out Fund process sentences

**Purpose:** Acceptance criteria sections sometimes contain boilerplate sentences
about the Fund's own review process — how the committee evaluates submissions,
when payment is released, and so on. These are not things the grantee must
deliver; counting them as criteria would inflate the checklist and mislead
reviewers. The bot identifies and skips them.

A sentence is skipped only if it matches a recognised process pattern **and**
does not contain any work-to-deliver words. Work always wins over process, so a
sentence like "the committee will review the published SDK" is kept because
"published" signals real deliverable content.

This filter applies to criteria collected from both section 5 (the milestone's
own section) and section 6 (the proposal-wide acceptance section).

**Complete sentence examples:**

| Sentence | Kept or skipped? |
|---|---|
| `The Tech & Ops Committee will review and accept each milestone.` | skipped — Fund process |
| `Each milestone will be evaluated by the fund.` | skipped — Fund process |
| `Acceptance of this milestone is determined by the committee.` | skipped — Fund process |
| `The committee will review the published SDK.` | kept — "published" is a work word |
| `Milestones are accepted once the library is deployed.` | kept — "deployed" is a work word |
| `The API is implemented and tested.` | kept — work words throughout |

---

## 8  Assigning scope to acceptance criteria

**Purpose:** In the proposal-wide acceptance section (section 6), not every
criterion sits under a bold milestone label. Some are free-standing bullet points
that mention a milestone in their own text, or use quantifiers like "each
milestone". Without scope assignment the bot would not know which milestone a
criterion applies to and could not correctly include or exclude it from the
current gate review.

This step is distinct from section 6: section 6 reads *structure* (which bold
heading container does a criterion fall under?), while this step reads *text*
(what do the words around a milestone mention say about scope?). Both can apply
to the same proposal-wide section: labelled entries are handled by section 6, and
unlabelled entries that mention milestones in prose are handled here.

Criteria collected from the milestone's own section (section 5) are already
scoped by being inside the right section, so they do not need scope assignment.

**Complete criterion examples:**

| Criterion text | Scope assigned |
|---|---|
| `in Milestone 2, the SDK must be published` | Milestone 2 (preposition "in") |
| `Milestone 3: test coverage > 80%` | Milestone 3 (clause start) |
| `from Milestone 2 onwards, all code is open-sourced` | Milestone 2 and later |
| `each milestone must include a demo` | every milestone |
| `upon completion of all milestones, the grant closes` | end-of-grant (not "every milestone") |
| `the crates built in M1 must be tested` | no specific scope ("built in" = past work) |
| `the library is deployed in M2` | Milestone 2 (passive voice restores the scope) |

---

## 9  Identifying bots and user mentions

**Purpose:** The bot reads issue comments to find reviewer input — votes,
sign-offs, and feedback. It needs to tell automated accounts (GitHub Apps like
GitHub Actions or Renovate) apart from human reviewers, so that bot activity is
not mistaken for human review.

GitHub App accounts always end their login with `[bot]`, and that suffix is the
only rule the gates use. When the bot picks the delivery report, it also passes
over two known accounts without the suffix, `git-vote` and `github-actions`; the
gates do not need this, since they see the vote app as `git-vote[bot]`.

**Complete login examples:**

| Login | Identified as |
|---|---|
| `github-actions[bot]` | bot (GitHub App) |
| `renovate[bot]` | bot (GitHub App) |
| `git-vote[bot]` | bot (the vote app, as the gates see it) |
| `git-vote` | human to the gates; passed over when picking the delivery report |
| `github-actions` | human to the gates; passed over when picking the delivery report |
| `alice` | human |
| `app-bot` | human (hyphen, not `[bot]`) |
