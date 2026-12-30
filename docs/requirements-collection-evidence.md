# Loading rules for evidence collection — overview

**Purpose.** The evidence-collection sub-step loads the evidence checklist: the
questions reviewers ask of a delivery report before a full review is worth
running (a release to check out, build steps, a deployed URL, and so on). The
evidence step later answers each question for the milestone under review and
stops the review when a blocking one is missing. This sub-step only loads and
validates the questions; it does not answer any of them.

**Input.** One file, `criteria/evidence-checklist.json`, read from the
project root. No GitHub reads happen here. The sub-step runs alongside the
gates sub-step and neither depends on the other.

**Output and how it is used.** The loaded checklist travels in `checks.json`
to the evidence step, which reads each item as follows.

| Piece of output | Used by |
|---|---|
| Item id (`EC-G1`, `EC-04`, …) | Evidence result; `EC-G2` is the one item reported when there is no delivery report, and under it the comment lists each criterion with no evidence (criteria with the same words share one line) |
| Kinds the item applies to (§ 3) | Evidence step: the item is asked only if the milestone delivers one of these kinds — except the security item, which is asked of any kind when a criterion names an internal audit, an internal security review or a penetration test |
| Trigger condition, optional (§ 3) | Evidence step: the item is asked only when this holds; no trigger means always |
| Signals that find the item present (§ 3) | Evidence step: decide whether the report gives what the item asks |
| Blocking condition (§ 3) | Evidence step: whether a missing answer stops the review |
| Title and "ask" text | Posted comment: what is missing and what the grantee should add; the model sees them too. For the item on steps that need a node, the ask is shortened when the criteria put those steps only on DevNet, TestNet or MainNet: update IDs or a link to the deployment |
| "When" line | Shown to the model with each ask ("Asked when …") |
| Exceptions that are no miss (`not_missing_if`) | Shown to the model with each ask ("Not missing if: …") |
| File note | Carried in `checks.json`; read by nothing |
| Checklist version | Stamped on the evidence result, so a result names the policy it used |

**Steps.** The bot works through four steps in order: reading the checklist
file, reading its structure, recognising every name the items use, and making
sure no two items share an id. Any failure stops the job (§ 5).

---

## 1  Reading the checklist file

**Purpose:** The checklist is Fund policy, kept as a file so that reviewers can
change it through a pull request without touching code. The bot reads it from a
fixed place on every run.

The path is always `criteria/evidence-checklist.json` under the project root.
There is no fallback copy and no built-in default: if the policy cannot be read,
it cannot be guessed.

**Complete examples:**

| Situation | Outcome |
|---|---|
| File present and readable | Continues to § 2 |
| File missing | Stops: "no checklist file at …" |
| File present but unreadable (permissions, a directory, …) | Stops: "the checklist file could not be read: …" |

---

## 2  Reading the file's structure

**Purpose:** The bot reads only the fields the decision needs. The file also
holds material for people — where each question came from, example issues,
what a report should contain — which the bot carries no use for.

The top level must have `version`, `note` and `items`. Each item must have
`id`, `title`, `when`, `applies_to`, `blocks`, `ask` and `present_if`;
`trigger` and `not_missing_if` are optional. Every other field is ignored, at
the top level (`types`) and in items (`report_should_contain`, `asked_in`,
`examples`, `sources`).

`not_missing_if` lists what does not count as a miss of the item, in words the
model reads. Without it, nothing is excepted; this also lets the checklist
inside an older run's `checks.json`, which has no such field, still load.

**Complete examples — top level:**

| Situation | Outcome |
|---|---|
| `version`, `note` and `items` present | Read |
| Extra `types` field present | Read — `types` ignored |
| `items` missing | Stops — required field |
| Not valid JSON (trailing comma, unclosed brace, …) | Stops |

**Complete examples — one item:**

| Situation | Outcome |
|---|---|
| All required fields, no `trigger` | Read — asked whenever its kinds apply |
| All required fields, `trigger` present | Read — asked only when the trigger holds |
| `trigger: null` | Read — same as no `trigger` |
| `present_if` missing | Stops — required field |
| `not_missing_if` present | Read — shown to the model with the item's ask |
| `not_missing_if` missing | Read — no exceptions |
| `asked_in`, `examples` or `sources` present | Read — those fields ignored |
| `trigger` misspelt (e.g. `triger`) | Read — the misspelt field is ignored, so the item is asked always |

The last row is the one gap in the strict load: a misspelt *optional* field
name is not caught.

---

## 3  Recognising the names the items use

**Purpose:** An item refers to the code by name: which kinds of milestone it
applies to, which signals find it present, and which conditions trigger it or
make it blocking. A name the code does not know would make the item quietly
never apply or never pass. The bot rejects any such name at load time, so a
typo in the policy cannot silently switch a question off.

Each name is looked up against the fixed list the code knows, ignoring case.
`applies_to` additionally accepts `all`, meaning every kind.

**Milestone kinds (`applies_to`):**

| Name | Milestone delivers |
|---|---|
| `all` | anything — the item is asked of every delivery |
| `code` | code, a library, an SDK or a Daml package |
| `deployed` | a deployed service or app |
| `docs` | documentation, research, design or training |
| `integration` | an integration, an upstream contribution or a CIP |
| `audit` | an audit or a security review |
| `usage` | usage or adoption |
| `node` | steps that need a running node or a LocalNet |
| `maintenance` | a maintenance period |
| `performance` | a performance or benchmark run |

**Complete examples — names:**

| Field and value | Accepted? |
|---|---|
| `applies_to: ["code", "docs"]` | Yes |
| `applies_to: ["All"]` | Yes — case ignored |
| `applies_to: ["library"]` | No — unknown milestone kind |
| `present_if: ["named_version"]` | Yes — known signal |
| `present_if: ["NAMED_VERSION"]` | Yes — case ignored |
| `present_if: ["named-version"]` | No — unknown signal (hyphen, not underscore) |
| `trigger: "publishes_package"` | Yes — known condition |
| `blocks: "always"` / `blocks: "never"` | Yes — known conditions |
| `blocks: "sometimes"` | No — unknown condition |

The full lists of signals and conditions are in
`src/Dfreview/Evidence/Checklist/Words.hs`.

---

## 4  Making sure item ids are distinct

**Purpose:** The evidence result, the posted comment and the no-report case all
refer to items by id. Two items with the same id would make one answer readable
as the other's. The bot checks the ids once the whole file has been read.

Ids are compared exactly, case included.

**Complete examples:**

| Item ids, in file order | Outcome |
|---|---|
| `EC-G1`, `EC-G2`, `EC-01` | Loaded |
| `EC-01`, `EC-02`, `EC-01` | Stops: "two items named EC-01" |
| `EC-01`, `ec-01` | Loaded — different ids (case differs) |

---

## 5  Stopping the job on failure

**Purpose:** Running the evidence step with a partial or guessed checklist
would under-check deliveries without anyone noticing. So any failure in §§ 1–4
stops the whole job during requirements collection, before any check runs,
with a message that names the problem. The gates sub-step running alongside is
cancelled with it.

| Failure | Message |
|---|---|
| File missing (§ 1) | `no checklist file at <path>` |
| File unreadable (§ 1) | `the checklist file could not be read: <reason>` |
| Bad JSON, missing field or unknown name (§§ 2–3) | `criteria/evidence-checklist.json: <parser message naming the problem>` |
| Repeated id (§ 4) | `criteria/evidence-checklist.json: two items named <id>` |
