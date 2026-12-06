# Proposals and the criteria expected of them

`Dfreview.Spec.RealProposalsSpec` reads every JSON file here. Each fixture holds a text and the criteria expected of it. The test requires the bot to read exactly those criteria from each milestone: the same ids, kinds, line numbers and words. It also compares two counts: how many proposal-wide criteria are not judged at the milestone, and how many proposal-wide sentences are left out because they only say how the Fund decides.

## Where the texts come from

| File | Text |
|---|---|
| `nodejumper-rust-sdk.json` | `proposals/2026-06-Nodejumper-rust-sdk.md` of the Fund's repository at commit `328429c9d33e`, the proposal behind milestone issue 554 |
| `unlockit-concordia.json` | `proposals/2026-04-Unlockit-concordia.md` at commit `bc51d68b743b`, the proposal behind milestone issue 539 |
| `x402-protocol-integration.json` | FTP's x402 proposal, with milestones numbered 1.1 to 1.3 and criteria written as sentences under a heading |
| `bitsafe-decentralization-manager.json` | BitSafe's proposal of PR 530, with an amendment that replaces Milestone 1 |
| `dev-fund-reviewer.json`, `dev-fund-reviewer-earlier.json` | This grant's own proposal, as approved and in an earlier draft: milestones as rows of a table |
| `two-milestones.json` | A small made-up proposal with two milestones |
| `body-go-sdk-milestone-4.json`, `body-dex-reference-milestone-3.json` | One milestone's section each, as the tracker copied it into the bodies of issues 274 and 313 |

All of these texts are fixtures of FTP's TypeScript prototype (`test/fixtures/spec/`, `test/fixtures/gates/`, and the proposal text kept in `test/fixtures/run-folders/` and `test/fixtures/dev-runs/`).

## The short cases

`cases-proposals.json` and `cases-bodies.json` each hold a list of fixtures of the same two shapes. Their texts are every text that the prototype's own tests give to its reader of criteria. Most are a few lines long and were written to try one layout or one wording. A case is named after the first eight characters of the SHA-256 hash of its kind and text.

The texts were recorded, since the prototype's tests build them in code. `record.patch` adds three lines to the prototype's `src/milestone/spec/criteria.ts`, which append each text the reader is given to the file named by `DFR_RECORD`. To record them again, apply the patch to a copy of the prototype and run its tests there:

```sh
patch -p1 < record.patch
DFR_RECORD=/tmp/recorded.jsonl OFFLINE=1 DFREVIEW_SKIP_STALE_CHECK=1 \
  node --import ./test/support/pages-double.ts --test 'test/**/*.test.ts'
```

Texts longer than 20,000 characters are left out. They test limits of size, which `Dfreview.Spec.CriteriaSpec` tests here with texts of its own.

## The listed differences

`differences.json` lists the cases that the bot is known to read differently from the fixture, in groups with a reason each. A case is named as in the test's output: `name/milestone` for a proposal, and `name` for an issue body. The test shows a listed case as pending, with its reason. It fails a listed case that agrees with its fixture, so the list cannot go on naming a difference that is gone.

## Where the expected criteria come from

They are what the prototype's own reader gives for the same text, at the prototype's version 0.2.0. The script `expected.mts` in this folder calls that reader and writes every fixture. It needs Node 24 and an unpatched checkout of the prototype:

```sh
node test/fixtures/proposals/expected.mts <prototype checkout> test/fixtures/proposals \
  proposals.json bodies.json /tmp/recorded.jsonl
```

`proposals.json` is a list of pairs `[name, path of the Markdown file]`, and `bodies.json` is a list of triples `[name, milestone number, path]`. These two name the texts of the table above. The last argument is the file of recorded texts, and may be left out.

The test therefore compares two readers; it does not say what the right reading is. Where the two agree on something odd, both have the oddity. One example is in the Nodejumper proposal: Milestone 4 holds a table of payment tranches, and both readers take its rows for milestone sections, numbered 150, 160 and 910 after the amounts in the "Tranche payout" column.

## How far the two readers agree

| Fixtures | Cases | Agree | Listed in `differences.json` |
|---|---|---|---|
| The named files | 38 | 38 | 0 |
| `cases-proposals.json` | 392 milestones | 392 | 0 |
| `cases-bodies.json` | 123 bodies | 111 | 12 |

`docs/review-notes.md` says how the reader came to agree, and gives the reasons for the 12 in plain words.
