# Design of the Haskell rewrite

This project is a rewrite of FTP's TypeScript prototype (`../dev-fund-reviewer-main`, about 83,000 lines of source and 250,000 of tests) as a small Haskell program that a person can read whole. It keeps what the approved grant proposal (`../2026-10-FTP-dev-fund-reviewer.md`) asks for and drops the rest. Compressed specs of each part of the prototype are in `../specs/*.md`.

## 1. What the bot does (kept)

One review is a chain of jobs on one run folder. Each job reads the JSON files of the jobs before it, by digest, and writes one of its own.

```
route                         an event of the Fund's repository: does it start a review?
start       -> start.json     who started it, the run limit, the grantee set, the champion, the deadline
(write start)                 the writer posts the status line
checks      -> checks.json    gates, then the code checks; no model
evidence    -> evidence.json  is the evidence complete? one small model pass + code; may stop the review
investigate -> investigate.json, queued.json   the model gives each criterion a draft verdict, every fact a location
sandbox     -> sandbox.json   the test host builds and tests the delivered code; signed result
assess      -> assess.json    a pass that reads the runs, then a pass that tries to disprove each verdict
verify      -> final.json, final.md   no model: opens every cited location again, renders the comment, applies the posting policy
(write publish)               the writer posts the comment and sets the board Status
manifest    -> manifest.json  the record of the run
```

Three programs, because they hold different things:

- `dfreview`: every job above except the writes. It never holds a write credential.
- `dfreview-write`: the writer. The only program that runs where the GitHub App's token is. It posts what `start.json` and `final.json` hold, after checking them again, and calls no model.
- `dfreview-host`: the test host's service. It holds the signing key and no GitHub credential.

## 2. What was dropped, and why

| Dropped | Why |
|---|---|
| The hand-written Markdown reader (8,000 lines), HTML tokenizer, Unicode tables | `cmark-gfm` is GitHub's own parser |
| Holding every text to GitHub's rendered page (`held.ts`, `page.ts`, page recorder and watcher, emoji table) | A self-check of the hand-written parser; with GitHub's parser there is nothing to hold |
| Gates-only refresh mode, held (deferred) runs, the global daily cap, folding of cancelled runs | Not in the proposal. The daily pass reviews a changed report and skips an unchanged one |
| Parts, gaps and overlaps of a verdict; the baseline at approval (`sinceApproval`) | The proposal asks for a verdict and a one-line reason per criterion |
| The grammar of decision words, confusable-character tables, per-language comment lexers | A sentence check keeps the rule: one plain sentence, no links, no quality or decision words |
| MS-DEADLINE, REF-QUOTE, RULES-STALE, coverage, the local Markdown report | Local-only heuristics, or covered by the model's `URL_TEXT` claims, which code re-opens |
| The report author as grantee by commit lookup | A listed reviewer links an author with `/verify @login` |
| The host re-planning and comparing shell commands sent to it | The plan sent to the host holds no command at all (§5) |
| HTTP cache on disk, JSON Schemas generated from zod, the `check-step` command, preflight | Standard-library work, or developer tooling outside a review |
| BLS pairing check of the randomness beacon (600 lines) | Two relays must agree and `randomness = sha256(signature)` is checked |
| Import of Actions run artifacts into the eval, name folding for macOS and Windows checkouts | Hardening of the eval gate beyond its stated behaviour |
| 250,000 lines of tests | Replaced by tests of the pure functions a consumer would notice |

## 3. Conventions

- GHC2024 with `OverloadedStrings`. **No `OverloadedRecordDot`, no `DuplicateRecordFields`**, no `RecordWildCards`, no `NamedFieldPuns`, no Template Haskell, no lenses, no monad transformers or effect systems, no type-level programming. Records have prefixed field names (`checkRule`) and plain accessor functions.
- Pure functions decide; thin `IO` functions read the world and call them. A function that needs to read something takes what it needs as an argument, or a record of `IO` actions (`Dfreview.Verify.Sources`), so the deciding part can be tested without a network.
- Failure that is part of the domain is `Either Text a` or a domain type (`Unverified`, `GateUnknown`). A job that cannot go on throws with `fail`.
- No partial functions (`head`, `fromJust`, incomplete patterns). No `error` outside "cannot happen" branches.
- Every module starts with a Haddock paragraph that says, in plain words, what it is for. Every exported name has a Haddock comment that says what it means, not how it works. Comments in the body say why, where the code cannot.
- One idea per function. A function longer than a screen is two functions. A module longer than about 250 lines is two modules.
- Imports: `Data.Text (Text)` and `Data.Text qualified as T`, the same for `Map`, `Set`, `ByteString`. Other imports list what they take.
- Regular expressions go through `Dfreview.Regex` (PCRE). Prefer `Data.Text` functions where they say it as clearly.
- Markdown goes through `Dfreview.Markdown` (cmark-gfm). Nothing else parses Markdown or HTML comments.
- JSON instances use `recordOptions`/`enumOptions` of `Dfreview.Json`.
- Wording the bot posts follows the prototype's where the behaviour is kept: plain sentences, no praise, no advice on how to decide.
- Tests: `hspec`, one `test/Dfreview/.../FooSpec.hs` per tested module, exporting `spec :: Spec`. Test what a consumer would notice of a pure function. No tests of wiring, of text that only echoes its input, or of defaults.

Type-check with `./check <files>` (no build products; safe to run while others edit). Run a spec with `./spec Dfreview.FooSpec`.

## 4. Modules

Types (written; change only by asking the owner of the design):

| Module | Holds |
|---|---|
| `Dfreview.Types.Check` | `Check`, `Status`, `Severity`, `TestCounts`, `findingId` |
| `Dfreview.Types.Milestone` | `Criterion`, `Spec`, `Proposal`, `ReportComment`, `Target`, `Context` |
| `Dfreview.Types.Run` | `Trigger`, `Mode`, `RunInfo`, `BotInfo` |
| `Dfreview.Types.State` | `BotState`, `RunEntry` |
| `Dfreview.Types.People` | `People`, `Person`, `Tagging`, `Grant`, `Capacity` |
| `Dfreview.Types.Gate` | `GateResult`, `Level` |
| `Dfreview.Types.Claim` | `ClaimInput`, `VerifiedClaim`, `Trust`, `Standing`, `Reason` |
| `Dfreview.Types.Verdict` | `Verdict`, `ItemVerdict`, `Assessment` |
| `Dfreview.Types.Evidence` | `EvidenceMap`, `Completeness` |
| `Dfreview.Types.Sandbox` | `Plan`, `QueuedRun`, `PlannedRun`, `RunRecord`, `SandboxResult`, `Signed` |
| `Dfreview.Types.Artifacts` | one record per file of the run folder |

Foundations (written): `Dfreview.Json`, `Dfreview.Regex`, `Dfreview.Text`, `Dfreview.Config`, `Dfreview.Artifact`, `Dfreview.GitHub`, `Dfreview.Http`, `Dfreview.Job.Env`.

Every other module exists as a stub whose signatures are the contract between the parts. An owner replaces the bodies, may add modules under its own prefix, and keeps the exported signatures of a stub unless they cannot work; a change to one is reported.

## 5. Decisions that differ from the prototype

- **Standing.** When code confirms a claim it also says what the claim can do for a verdict: `Observed` (a fact the bot read or ran itself, at a time the team cannot set), `Failed`, `Stated` (somebody's word) or `Unverifiable`. The verdict rules read only that. Met needs an `Observed` claim and no `Failed` or `Unverifiable` one. Can't verify needs an `Unverifiable` one. Partly met and Not met cite no run-limit reason.
- **Before the report.** `Target.targetBeforeReport` says whether a time GitHub recorded shows the delivered commit was there when the report was posted. A claim at a commit without it is `Stated`, not `Observed`.
- **The plan holds no command.** The jobs on GitHub send the test host the delivered commits and the runs the model asked for, each a template with arguments (`QueuedRun`). The host plans every command itself (`Dfreview.Sandbox.Plan`), so there is nothing to re-plan and compare.
- **One source of pages.** `Sources.sourcePage` reads a page; the loop's `read_page` tool and the claim checker use the same one, and the verify job reads the page again.
- **Runs.** Two modes: `review` and `measure`. A run is charged when someone in the grantee set started it; three charged runs per issue per UTC day.
- **The host key** in `config/test-host.json` is the 32 bytes of an Ed25519 public key in base64.
