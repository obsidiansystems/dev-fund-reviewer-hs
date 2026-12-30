# Requirements collection

Status: current.

Before the pipeline can check anything, it has to know *what* to check. Requirements collection is the phase where that picture is assembled — across four distinct layers, each drawing from a different source of authority and answering a different question.

This page explains why each layer exists, what it contributes, and how the layers relate to each other.

---

## The four layers at a glance

| Layer | Question | Source | When |
|---|---|---|---|
| Check rules | What named checks does the system know, and how severe is a failed one? | `criteria/dev-fund.json` | Loaded on demand by the checks step |
| Process gates | Has the committee's procedural process been followed? | `config/gates.yml` | Step 1 (`staticAnalysisJob`) |
| Proposal criteria | What did this grantee specifically promise to deliver? | The approved proposal text | Step 1 (`staticAnalysisJob`) |
| Evidence checklist | Is the report complete enough to warrant a full review? | `criteria/evidence-checklist.json` | Loaded in step 1, applied in step 2 |

They are not four ways of saying the same thing. Each asks something the others cannot:

- The **check rules** say what the system is capable of checking and how severe a failed check is, unless the check gives a lesser fault a lower severity.
- The **process gates** say whether the committee's own process ran correctly on this milestone — independent of what the grantee delivered.
- The **proposal criteria** say what this specific grantee committed to, in their own words, in their approved proposal.
- The **evidence checklist** says whether the report is structurally complete enough to run the AI review — a gate on the review's feasibility, not its outcome.

---

## Architecture

### Step-1 pipeline

The step-1 job (`Dfreview.Job.StaticAnalysis`) orchestrates three independent steps — requirements collection, gates, and code checks — and assembles their results into `checks.json`. None of the three steps imports from either of the other two; `StaticAnalysis` is the only module that connects them.

```mermaid
flowchart LR
    subgraph Step1["Step 1 — StaticAnalysis (staticAnalysisJob)"]
        direction TB
        RC["RequirementsCollection\ncollectRequirements"]
        G["Job.Gates\ncollectGates"]
        C["Job.Checks\ncollectChecks"]
    end

    RC -->|"issue · comments · spec · reports\n(for gates)"| G
    RC -->|"repos · links · issueRef …\n(for checks input)"| C
    G -->|"[GateResult]"| out["checks.json\n(StaticAnalysisArtifact)"]
    C -->|"Context · [Check]"| out
    RC -->|"Checklist"| out
```

### RequirementsCollection internals

`collectRequirements` delegates to three private sub-steps, each named after the downstream consumer it feeds. The first two make IO calls; the third is pure.

```mermaid
flowchart TD
    FG["collectForGates\n───────────────\nIO · GitHub API\ngetIssue · getComments · loadSpec"]
    FE["collectForEvidence\n───────────────\nIO · file read\nloadChecklist"]
    FC["collectForChecks\n───────────────\npure\npickReport · deliveredRepos"]

    FG -->|GatesData| FC
    FG -->|GatesData| CR["CollectedRequirements"]
    FC -->|ChecksData| CR
    FE -->|Checklist| CR
```

`collectForGates` and `collectForEvidence` are independent of each other — neither depends on the other's output. `collectForChecks` depends on `GatesData` because it derives the delivery report and repositories from the issue and comments that the gates sub-step already read.

### How the evidence checklist travels

The checklist is loaded in step 1 and applied in step 2. It travels between them inside `checks.json`.

```mermaid
flowchart LR
    CE["collectForEvidence\nloads + validates\ncriteria/evidence-checklist.json"]
    CE -->|"Checklist\n(reqsChecklist)"| CR["CollectedRequirements"]
    CR -->|"checksChecklist\n(StaticAnalysisArtifact)"| art["checks.json"]
    art -->|"checksChecklist checks"| EV["Job.Evidence\ndecideWith checklist facts"]
```

Parse-time errors — a misspelled signal name, a duplicate item id — are caught in step 1 before any code check runs. The evidence job receives a structurally correct `Checklist` and focuses solely on the decision.

---

## Layer 1: Check rules

**`criteria/dev-fund.json` → `Dfreview.Config.Rules`**

Every named check in the system — MS-DELIVERY, MS-EVIDENCE, AT-ATTEST, MS-FILES, and so on — is registered here. A rule carries its id, severity, and title. `loadRules` reads the file and indexes rules by id; `check` builds a `Check` from that index, filling in severity from the rule. A check may give a lesser fault a lower one, as `Checks.Unfinished` does. When a rule id is not in the index, `check` falls back to `Minor` severity rather than failing the run, so a check that references an unregistered rule produces a result rather than stopping the pipeline.

`loadRules` is called by `Dfreview.Job.Checks.collectChecks` at the start of each code-checks run, so only the step that uses rules pays the cost of reading the file.

The quote-grounding mechanism present in the reference implementation — a `source` document and verbatim `quote` for each rule, used to retire rules whose Fund policy backing has been removed — has not been ported. The Haskell `Rule` type carries only id, severity, and title.

---

## Layer 2: Process gates

**`config/gates.yml` → `Dfreview.Gates`, `Dfreview.Job.Gates`**

Where the check rules ask "did the grantee prove X?", the gates ask "has the committee done Y?". They are procedural — they verify that the milestone review process was followed, not that the milestone was delivered correctly.

Three gates are defined:

- **Champion endorsement** — has the assigned champion reviewed and endorsed this delivery?
- **Open vote** — what is the state of the GitVote vote on this milestone, and are there any conditions that flag it?
- **Unmerged dependencies** — are there open PRs changing the proposal, prior milestones without evidence of acceptance, or upstream PRs the acceptance criteria require to be merged?

`config/gates.yml` is under committee control and changes go through pull requests. This separates the committee's procedural requirements from the bot's code: the committee can adjust what it checks for without touching any Haskell.

`runGates` runs the full gate list from the config file. It never throws: every gate dispatch is wrapped in `try`, so a gate that raises an exception becomes an `unknownGate` result with the exception message rather than stopping the run. An id the gate list names twice is detected before dispatch — only the first entry runs; the second becomes `unknownGate` with an explanation. An id the bot has no implementation for also becomes `unknownGate`, listing the ids it does know.

Gates run in step 1, before any model call. They never stop the review — each produces pass, flag, or unknown, and those results are reported alongside the full review.

Measurements with a cutoff skip the gates entirely. The gates read the issue in its live state, so they have no meaningful answer for a past-dated review. `collectGates` in `Dfreview.Job.Gates` returns an empty list with an explanatory note when `startAsOf` is set.

The gate results play no part in how a daily run finds a change. `checksReportHash` is a hash of the issue's body and its delivery comments, and `checksUnchanged` says that a daily run found it as the posted review left it. When only the gates have changed, the daily pass starts no review.

The raw data gates consume — the issue, all pre-cutoff comments, and the loaded spec — is gathered by `collectForGates` inside `RequirementsCollection`. `StaticAnalysis` extracts those fields from `CollectedRequirements` and passes them to `collectGates`, together with the board from `board.json` when the writer has read it.

---

## Layer 3: Proposal acceptance criteria

**Proposal text → `Dfreview.Spec`, `Dfreview.Spec.Milestone`**

The most variable layer. Where the check rules and gates are uniform across every milestone, the proposal criteria are specific to this grantee's commitments.

A proposal is a natural language Markdown file, written by the grantee and approved by the committee. `loadSpec` resolves which proposal file to read, trying each PR number the issue names in order. A merged PR wins over an unmerged head; a head-only tie is remembered but replaced if a merged PR is found later in the list. If no PR gives the milestone's section, the pipeline falls back to the issue body, with the reason recorded in `specSource`.

`loadSpec` is called inside `collectForGates` in `RequirementsCollection`, alongside the issue and comment reads. All three are GitHub API reads that share the same asOf cutoff, so grouping them reflects the actual dependency structure. The resulting `Spec` surfaces in `CollectedRequirements.reqsSpec`, from which both the gates step and the checks step read it.

The result is a `Reading` struct that separates criteria into distinct groups:

- **`readingItems`** — the section's own criteria, plus proposal-wide entries that explicitly name this milestone.
- **`readingGeneral`** — criteria the proposal declares hold for every milestone.
- **`readingGrant`** — criteria for the whole grant, judged with the proposal's last milestone, where the comment names them.
- **`readingNotJudged`** — proposal-wide criteria set for other milestones, or for the whole grant when this milestone is not its last; listed but not checked. The comment shows each point of one on a line of its own.
- **`readingProcess`** — sentences about how the Fund decides, numbered P1, P2, … and never judged.
- **`readingOutside`** — paragraphs that stand outside the lists, in the section or in a proposal-wide section where they name this milestone. The comment shows them, and they are not judged. Where they name a tag or a release and MS-REF found none in the report, the comment says that after them.

`readingCriteria` assembles the first three into a flat list of `Criterion` values: deliverables numbered D1, D2, … and acceptance criteria numbered A1, A2, … The numbering is computed by `numbered` in `Dfreview.Spec.Draft`, which calls `kept` first to drop items that name nothing, such as a number, or that only restate the milestone title.

Criteria are extracted from a section by one of three strategies in `sectionDrafts`:

- **`Dfreview.Spec.Walk`** — the primary path, for label-structured criteria (a "Deliverables" subheading followed by a list). Where the labels name acceptance criteria and no deliverable, `withTitled` reads the lists under the section's other titles as the deliverables.
- **`Dfreview.Spec.Bare`** — the plain-list fallback, used when `Walk` finds nothing.
- **`Dfreview.Spec.Tables`** — for sections that are rows in a Markdown table. The row's description, scope or details join its deliverable.

One important boundary: sentences that describe how the Fund decides ("The committee accepts…", "Payment is released when…") are identified by `isProcess` and separated as process criteria. They are not checked — they describe a governance process, not a deliverable fact that can be verified.

A second boundary involves amendments. When a section is flagged as a replacement (`sectionReplacement`), its entries in proposal-wide acceptance sections are excluded — criteria from the superseded section are skipped with a note. What counts as the milestone's requirements is always the currently approved text.

Scope attribution for free-floating sentences in proposal-wide sections is fully automated. `scopeOf` reads the criterion's own words first, then the words that lead into its list, the first sentence of its paragraph when that ends in "the following", or the heading over its line, all from `Dfreview.Spec.Leads`. A criterion scoped to `Every` becomes a general criterion; one scoped to a named set of milestones joins this milestone's items if its set includes this milestone, or `readingNotJudged` otherwise; one with no scope goes to the grant list at the proposal's last milestone. When the proposal has a single milestone, all shared acceptance criteria are assigned to it directly — the scoping machinery is bypassed.

Any criterion exceeding `maxCriterion` (8,000 characters) causes the entire milestone to return no criteria. The check cannot safely judge a criterion it cannot fully read, so it refuses to judge any of them rather than partially checking the milestone. `firstOver` detects this case; when it fires, `milestoneReading` returns an empty `readingItems` and records the line of the offending item in a note.

---

## Layer 4: Evidence checklist

**`criteria/evidence-checklist.json` → `Dfreview.Evidence.Checklist`, `Dfreview.Evidence.Kinds`**

The proposal criteria say *what* was promised. The evidence checklist asks a prior question: is there enough in the report to even begin verifying it?

The checklist has 25 items, each covering a structural property of the delivery report — not "is the milestone met" but "is there something here to look at": a link to the delivered code, a package version, a test command, an update ID. Items are tagged by milestone type (`applies_to`) and filtered to the applicable ones by detecting the milestone's type from keywords in the criteria text, and from a package version or a pull request into another repository in the report.

### Loading (step 1 — requirements collection)

`collectForEvidence` in `RequirementsCollection` reads and validates the checklist at the start of step 1, beside the reads from GitHub. A file that does not exist, cannot be read, or fails validation stops the job immediately — the policy cannot be guessed.

The key design decision is that all names in the checklist file — every kind in `applies_to`, every signal in `present_if`, every condition in `trigger` and `blocks` — are validated at JSON parse time by `loadChecklist`. The named values resolve through typed parsers (`kindOfName`, and the parsers for `Signal` and `Condition`), so a misspelled name fails the load with a clear error rather than silently dropping items or matching the wrong signal. A file that parses is therefore guaranteed to reference only names the code knows. Item ids are checked for duplicates by `checkNames` for the same reason: an item can never be read for another.

The parsed `Checklist` is carried in `CollectedRequirements.reqsChecklist`, placed into `StaticAnalysisArtifact.checksChecklist` by `StaticAnalysis`, and serialized into `checks.json`.

### Applying (step 2 — evidence)

`Job.Evidence` reads the `Checklist` from `checksChecklist checks` — the deserialized `StaticAnalysisArtifact` read from `checks.json`. It calls `decideWith checklist facts` twice, first without the model's map to find the asks that the evidence pass looks at once more, then with the map, and writes the second result to `evidence.json`. Its asks are in the checklist's words, but for one: where the criteria put the steps that need a node only on DevNet, TestNet or MainNet, it asks for the update IDs of the transactions there or a link to the deployment.

### Milestone type detection

Milestone type detection lives in `Dfreview.Evidence.Kinds.milestoneKinds`. It reads each kind's pattern against the criteria texts, adds the kinds that the report itself gives, and returns the set of applicable kinds. Five non-obvious behaviors govern this detection:

- **Negation handling.** A pattern matched in a phrase a negation stands before ("has not yet been audited") contributes no kind. The negation regex looks up to three words back, plus the `non-` prefix joined directly to the matched word.
- **The team's own audit.** An internal audit, security review or penetration test adds no `Audit` kind: the item of that kind asks for an auditor's report, and the one on the security review asks about the team's own, whatever kinds the milestone is of.
- **Others' production use.** "production" in a clause that says other teams use the work ("at least 5 Featured Apps use the SDK in production") adds no `Deployed` kind.
- **First-clause restriction.** For kinds that a criterion can only be by its own declaration — Audit, Usage, Maintenance, and Performance — the pattern is tested against each item's first clause only, cut by `leadOf` at the first semicolon or sentence end. A remark in a trailing clause ("… for all existing users") cannot add a kind.
- **Report-driven types.** The report itself can add `Code` (when it names a package version in backtick notation) and `Integration` (when it links a pull request into a repository that is neither delivered nor the Fund's own), regardless of what the criteria say.

The intuition: a full AI review is expensive, and some submissions arrive without the basic artifacts that make a review possible. Rather than spending model budget on an evidently incomplete submission, the evidence step identifies what is missing and stops the review, posting to the grantee what they need to add. This is a feasibility gate, not a quality judgment.

---

## How the layers interact

The check rules underpin nearly every static check. A check is made with `check` from `Dfreview.Config.Rules`, which fills in severity from the rule. Only the check that says whether a delivery report was found and the one that says whether the criteria could be read are built in `Dfreview.Job.Checks`, each with its severity written in the code.

The proposal criteria feed the evidence checklist: `milestoneKinds` reads both the criteria text and the report to classify the milestone, and that classification filters which checklist items apply. A milestone's promises shape which evidence is required.

In the pipeline, the layers stack in order of generality to specificity:

```
Check rules        — loaded on demand by Job.Checks; used throughout that step
Process gates      — run in step 1 (Job.Gates), uniform across milestones
Proposal criteria  — gathered in step 1 (RequirementsCollection), specific to this milestone
Evidence checklist — loaded in step 1 (RequirementsCollection), applied in step 2 (Job.Evidence)
```

Of the four layers, only the evidence checklist can stop a review. Otherwise the investigate and assess jobs run, whatever the gates and the code checks found.

---

## Module reference

### Orchestrator and the three steps

| File | Role |
|---|---|
| `src/Dfreview/Job/StaticAnalysis.hs` | Orchestrator — sequences the three steps, assembles `StaticAnalysisArtifact`, writes `checks.json` |
| `src/Dfreview/Job/RequirementsCollection.hs` | Step 1a — reads the issue, comments, spec, and checklist policy; derives delivery data |
| `src/Dfreview/Job/Gates.hs` | Step 1b — runs process gates from `config/gates.yml` |
| `src/Dfreview/Job/Checks.hs` | Step 1c — resolves commits, opens workspace, runs all code checks |

### Output type

| File | What it defines |
|---|---|
| `src/Dfreview/Types/Artifacts.hs` | `StaticAnalysisArtifact` — the record written to `checks.json` |

### Code check functions (called by `Job.Checks`)

| File | What it checks |
|---|---|
| `src/Dfreview/Checks/Delivered.hs` | Delivery report and commit references |
| `src/Dfreview/Checks/Links.hs` | Links in the report |
| `src/Dfreview/Checks/Files.hs` | Expected files in delivered repositories |
| `src/Dfreview/Checks/Versions.hs` | Package versions |
| `src/Dfreview/Checks/Names.hs` | The settings that the README and the report name, and the names the delivered tests need |
| `src/Dfreview/Checks/OnChain.hs` | On-chain references |
| `src/Dfreview/Checks/Attestations.hs` | Attestations, posted test logs and linked GitHub Actions runs |
| `src/Dfreview/Checks/Hidden.hs` | Hidden or obfuscated content |
| `src/Dfreview/Checks/Unfinished.hs` | Lines of the report still to be filled in |
| `src/Dfreview/Checks/Usage.hs` | Usage evidence |
| `src/Dfreview/Checks/Input.hs` | `CheckInput` — the per-check input record |

### Data sources for `RequirementsCollection`

| File | What it provides |
|---|---|
| `src/Dfreview/Evidence/Checklist.hs` | `loadChecklist` — parses and validates `criteria/evidence-checklist.json` |
| `src/Dfreview/Spec.hs` | `loadSpec` — resolves and parses the proposal criteria |
| `src/Dfreview/Config/Rules.hs` | `loadRules` — indexes check rules from `criteria/dev-fund.json` (loaded on demand by `Job.Checks`) |
| `src/Dfreview/Workspace.hs` | Unpacking and reading delivered repositories (used by `Job.Checks`) |

### Shared environment and entry points

| File | Role |
|---|---|
| `src/Dfreview/Job/Env.hs` | `Env` — the shared job environment (GitHub client, HTTP client, root path, limits) |
| `app/dfreview/Main.hs` | CLI entry point; the `collect` subcommand runs `staticAnalysisJob` |
| `src/Dfreview/Job/Review.hs` | Local end-to-end review runner; calls `staticAnalysisJob` as one of its steps |
