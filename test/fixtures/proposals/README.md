# Proposals and the criteria expected of them

`Dfreview.Spec.RealProposalsSpec` reads every file here and holds the bot's reading of each milestone to the criteria the file expects: their ids, kinds, lines and words, how many proposal-wide criteria are not judged at the milestone, and how many sentences only say how the Fund decides.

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

## Where the expected criteria come from

They are what the prototype's own reader gives for the same text, at the prototype's version 0.2.0. `expected.mts` in this folder calls that reader and writes these files. It needs Node 24 and a checkout of the prototype:

```sh
node test/fixtures/proposals/expected.mts <prototype checkout> test/fixtures/proposals proposals.json bodies.json
```

`proposals.json` is a list of `[name, path of the Markdown file]`, and `bodies.json` a list of `[name, milestone number, path]`.

So the spec is a comparison of two readers, not a statement of what is right. Where the two agree on something odd, the oddity is in both: in the Nodejumper proposal, both take the rows of Milestone 4's table of tranches for sections numbered 150, 160 and 910, after the amounts in its "Tranche payout" column.

The first comparison found 18 of 36 milestones read differently. `docs/review-notes.md` lists what was changed in the reader to close each difference.
