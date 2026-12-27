# Canton Development Fund: process rules for reviewing milestone deliveries

Scope: how Dev Fund grants are proposed, approved, tracked, accepted and paid, and which rules a milestone review applies. Repo: `canton-foundation/canton-dev-fund`. Governing document: CIP-0100. Checked 2026-10-15; workflows and practice change.

## 1. Funding source and payment unit

- CIP-0082 allocates 5% of future Canton Coin (CC) emissions to the fund. There is no premine or treasury. [https://github.com/canton-foundation/canton-dev-fund/blob/main/README.md]
- In Splice, `Issuance.daml` computes `amuletsToIssueToDevelopmentFund = amuletsToIssueInRound * developmentFundPercentage`, with `developmentFundPercentage = fromOptional 0.05 config.optDevelopmentFundPercentage` (a config value, default 5%). Splice moved from `hyperledger-labs/splice` to `canton-network/splice`; old URLs redirect. [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/Issuance.daml]
- Grants are in CC, budgeted quarterly, paid per milestone after acceptance, and may be paused or stopped if milestones are missed. [https://github.com/canton-foundation/canton-dev-fund/blob/main/README.md]
- There is no MSA or other legal agreement with grantees. Disputes go through the appeals process (section 2). [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]

## 2. Roles

| Body | What it does |
|---|---|
| Tech & Ops Committee (T&O) | Main governance body. Owns spending decisions and fund effectiveness. Any Canton Foundation member organization may attend. |
| Voting members ("Voting Group") | 5 voting members and 2 alternates, elected quarterly. Quorum is 3. They make the decisions in practice and meet weekly. GitVote binding voters are the GitHub team `tech-ops-voting`. |
| Core Contributors Group | Technical members of orgs with proven contributions. Assess proposals and "the quality of delivered proposals". |
| Security Subcommittee | Small trusted group for security-critical proposals. May commission undisclosed security work, disclosed later under a disclosure policy. |
| OSS Maintainers | Lead Canton, Daml, Splice and the OSS wallet. They can block changes to core repos. T&O should fund core-repo changes only with maintainer buy-in. |
| Operations Subcommittee | Reporting, communications, operational coordination. |
| Champion | A T&O member who guides an external proposer and represents them in committee. No champion means no discussion and no funding. |
| SIGs | Open to any ecosystem participant. They review proposals, give feedback and may act as champions. SIG membership alone does not give formal Champion status. |

[https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md] [https://github.com/canton-foundation/canton-dev-fund/blob/main/README.md] [https://github.com/canton-foundation/canton-dev-fund/blob/main/sig-directory.md] [https://github.com/canton-foundation/canton-dev-fund/blob/main/.github/.gitvote.yml]

Appeals: any 20% of the full committee can force a vote. It goes on the agenda of the next meeting at least 7 days later and needs a 2/3 majority of attendees. The result is final, cannot be appealed again for a quarter, and cannot be overturned by the voting members. [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]

## 3. Proposal lifecycle

1. Submit a PR titled `Proposal: <Project Name>`. The file goes under `proposals/<project-name>.md` (individual initiative) or the matching `rfps/<category>/` folder (RFP-aligned). [https://github.com/canton-foundation/canton-dev-fund/blob/main/README.md] [https://github.com/canton-foundation/canton-dev-fund/blob/main/rfps/README.md]
2. Bots run only when a PR touching `proposals/**` is opened (`pull_request_target`, `opened`). They search the PR body and the proposal file.
   - `rfp-category-check.yml` matches keywords against 28 labels, `rfp-01:party-hosting` through `rfp-28:security-governance`. With no match it comments, **closes the PR** and adds `needs-rfp-category`. This is stricter than the README, which still allows individual initiatives. Closed PRs can be reopened: amendment #862 carries `needs-rfp-category` and was merged. [https://github.com/canton-foundation/canton-dev-fund/blob/main/.github/workflows/rfp-category-check.yml] [https://github.com/canton-foundation/canton-dev-fund/pull/862]
   - `sig-label-check.yml` applies any of 17 SIG labels found in the text (for example `canton-apis`, `wallet-apps`). Otherwise it adds `needs-sig-label`. It does not close the PR. [https://github.com/canton-foundation/canton-dev-fund/blob/main/.github/workflows/sig-label-check.yml]
   - Files under `rfps/**` trigger no bot. PR #858 (an `rfps/` file) was merged on 2026-10-09 with no labels. [https://github.com/canton-foundation/canton-dev-fund/pull/858]
   - History: PR #316 (2026-05) added `champion-check.yml` (labels `champion-confirmed` / `needs-champion`, closed PRs with no champion) and `aipricheck.yml` (sent a LOW/MEDIUM/HIGH score to a Slack webhook, not to the PR). PR #852 (2026-09-22) removed both. The labels remain on older PRs. [https://github.com/canton-foundation/canton-dev-fund/pull/316] [https://github.com/canton-foundation/canton-dev-fund/pull/852]
3. Board states: `In Review` (champion or reviewer assigned), `Needs Champion`, `Needs Revision`, `Ready for Vote` (about one week), "Needs Review by Core Contributors / Security". Related labels: `Core/...` and `Security/...` (`needs review`, `revision needed`, `ready for vote`). [https://github.com/canton-foundation/canton-dev-fund/blob/main/Development%20Fund%20Proposal%20Review%20Process.md] [https://github.com/canton-foundation/canton-dev-fund/labels]
4. The committee reviews at most 3 proposals a week from one organization or champion. [https://github.com/canton-foundation/canton-dev-fund/blob/main/README.md]
5. Approved proposals are usually labelled `Approved` and merged. Example: PR #407 was merged with `canton-apis, Approved, champion-confirmed` and had no GitVote on the PR. #858 was merged with no labels, so treat the merge into `main` as the practical signal. [https://github.com/canton-foundation/canton-dev-fund/pull/407]
6. Changes after approval are PRs editing the proposal file, often titled `[Amendment] ...`. PR #862 reordered milestones with "Funding amounts and acceptance criteria unchanged". On #750 a GitVote was opened, cancelled, and the PR merged as `Approved`. [https://github.com/canton-foundation/canton-dev-fund/pull/862] [https://github.com/canton-foundation/canton-dev-fund/pull/750]

## 4. Required proposal content (what a delivery is measured against)

Template headers: Abstract; Specification (Objective, Implementation Mechanics, Architectural Alignment, Backward Compatibility); Milestones and Deliverables (`### Milestone N: (Name)` with Estimated Delivery, Focus, Deliverables / Value Metrics); Acceptance Criteria; Funding (payment per milestone "upon committee acceptance"; Volatility Stipulation); Co-Marketing; Motivation; Rationale. [https://github.com/canton-foundation/canton-dev-fund/blob/main/proposals/_template.md]

Default acceptance criteria in the template:
- Deliverables completed as specified for each milestone.
- Demonstrated functionality or operational readiness.
- Documentation and knowledge transfer provided.
- Alignment with stated value metrics.

The template also says acceptance "is to be based on value to the ecosystem and not delivery of an artifact". Its example: "10 dApps adopting this capability by August" shows value. "100% of CI/CD tests passing" does not. [https://github.com/canton-foundation/canton-dev-fund/blob/main/proposals/_template.md]

CIP-0100 rules for milestones:
- Milestones are incremental. Each is usually no larger than one quarter of the expected delivery, with time estimates and acceptance criteria the T&O or the contributor group can evaluate.
- Grants are "generally expected to be weighed towards adoption milestones".
- Where appropriate, an ongoing "maintenance" milestone applies quarter on quarter after initial delivery.
[https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]

Evaluation principles: public good (a shared asset, not mainly one org's benefit); sustainability (who operates and maintains it after the grant); adoption as the primary success indicator; alignment with ecosystem priorities. [https://github.com/canton-foundation/canton-dev-fund/blob/main/Development%20Fund%20Proposal%20Review%20Process.md] Proposal documents are CC0. Software should state its own license, commonly Apache-2.0. Purely private or proprietary work is not funded. [https://github.com/canton-foundation/canton-dev-fund/blob/main/README.md]

## 5. Milestone issues: how they are created

Two formats exist. Search for both.

- **Automatic** (`milestone-tracker.yml`): runs when a PR touching `proposals/**` is merged. It parses headings matching `^#{2,4}\s+\*{0,2}\s*[Mm]ilestone\s*(\d+(?:\.\d+)?)...[:.\-–—]`. It creates a parent issue `PR #<n> — <PR title>` labelled `proposal-tracking`. Each milestone becomes `PR #<n> — Milestone <N>: <title>` (label `milestone-tracking`, sub-issue; body starts `Parent: #<x>`, `PR: <url>`). If nothing matches, one parent issue says "No milestones were automatically detected." [https://github.com/canton-foundation/canton-dev-fund/blob/main/.github/workflows/milestone-tracker.yml] [https://github.com/canton-foundation/canton-dev-fund/issues/731]
- **Manual** (Foundation staff): usually `<Proposal title> #<PR> - Milestone N: <name>`, with variants (`—`, or no dash as in #647). The body is the milestone section copied from a comment ("Originally posted by ..."). Monthly maintenance grants get one issue per month, for example `... Maintenance of Splice Open Source #47 - October`. Staff on one such issue: "Continued work, only need to vote each quarter." [https://github.com/canton-foundation/canton-dev-fund/issues/554] [https://github.com/canton-foundation/canton-dev-fund/issues/900] [https://github.com/canton-foundation/canton-dev-fund/issues/424]
- Every merged PR touching `proposals/**` fires the tracker again, so one milestone can have several issues, for example #724 `PR #681 — Milestone 1` and manual #837 `... #530 - Milestone 1`. As of 2026-10-15 no `milestone-tracking` issue carried a GitVote; votes and payments were on manual issues. Deliveries can appear on both: the DPM Trace M1 delivery was posted on auto issue #731 and manual #821, and the vote ran on #821. Search titles for `#<proposal PR number>` and the milestone name. [https://github.com/canton-foundation/canton-dev-fund/issues?q=label%3Amilestone-tracking] [https://github.com/canton-foundation/canton-dev-fund/issues/821]
- The tracker ignores `rfps/**`. PR #858 got no tracking issue. [https://github.com/canton-foundation/canton-dev-fund/pull/858]

## 6. Delivery report: expected content

There is no delivery-report template. Measure against the milestone text and the template's acceptance criteria. Delivery comments in #554 (accepted, paid) and #731/#821 (vote open) contained some or all of the following (observed practice, not a rule) [https://github.com/canton-foundation/canton-dev-fund/issues/554] [https://github.com/canton-foundation/canton-dev-fund/issues/731]:
- a one-paragraph statement of what was delivered;
- repo URL and license, a release tag, and published packages or binaries with versions;
- a recorded demo and reproduction steps a reviewer can run;
- each deliverable or acceptance criterion restated, with evidence (#731 adds a Yes per criterion);
- delivery date against the estimated or hard deadline;
- a funding line such as `<amount> CC upon committee acceptance`.

Foundation reviewers test claims directly: in #554 a reviewer installed the crate and ran the tests, and in #821 a reviewer ran all five shipped examples. [https://github.com/canton-foundation/canton-dev-fund/issues/554] [https://github.com/canton-foundation/canton-dev-fund/issues/821]

Maintenance milestones need evidence of the work done. On #647 the vote opened the day the Q2 maintenance documentation (#424: a Splice issue link and a screenshot) was posted: "Its completion enables Q3 maintenance grants to be accepted." [https://github.com/canton-foundation/canton-dev-fund/issues/647] [https://github.com/canton-foundation/canton-dev-fund/issues/424]

## 7. Acceptance vote and payment

- CIP-0100 process: the T&O assesses each milestone claim against the stated acceptance criteria and, for technical deliveries, *should* ask the contributor group to assess it. On completion it votes on continuation and budgets the next quarter. If acceptance is late or the criteria are disputed, it may halt the grant or renegotiate it as a new proposal. [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]
- GitVote (`.github/.gitvote.yml`): binding voters are the `tech-ops-voting` team. `duration: 21d`, `pass_threshold: 51`, `close_on_passing: false`, audit enabled. [https://github.com/canton-foundation/canton-dev-fund/blob/main/.github/.gitvote.yml]
- Commands seen: `/vote` (staff open a vote), `/check-vote` (status table; anyone, at most once a day), `/cancel-vote`. Voters react 👍 (for), 👎 (against) or 👀 (abstain). Labels: `gitvote`, `gitvote/open`, `gitvote/closed`, `gitvote/passed`, `gitvote/failed`. [https://github.com/canton-foundation/canton-dev-fund/issues/554] [https://github.com/canton-foundation/canton-dev-fund/issues/821]
- The threshold is 51% **of all binding voters**, not of votes cast. On #476 the first vote (2 for, 0 against, 3 not voted: 40%) closed as "did not pass", and `/vote` was opened again the same day. [https://github.com/canton-foundation/canton-dev-fund/issues/476]
- Staff may combine binding votes across rounds and declare a pass. On #476 the second round closed at 20%, but staff counted the first round's votes and paid; the issue still shows `gitvote/failed`. On #821 staff wrote "combining votes this passes" at 40%. Read staff comments, not only labels. [https://github.com/canton-foundation/canton-dev-fund/issues/476] [https://github.com/canton-foundation/canton-dev-fund/issues/821]
- Payment practice: staff ask the PR author for the recipient party ID in the issue, with a copy to `operations@canton.foundation`. On #821 staff asked for an internal (validator-hosted) party because "generally external wallets are not able to mint from a DFM Coupon". Staff then post "Test sent via ..." and "Paid via <explorer link>". Payment has been posted before the 21-day vote formally closed (#554, #647). [https://github.com/canton-foundation/canton-dev-fund/issues/554] [https://github.com/canton-foundation/canton-dev-fund/issues/647] [https://github.com/canton-foundation/canton-dev-fund/issues/821]

On-ledger payment mechanics (Splice). CIP-0100: the Foundation's "development fund manager" party creates a minting right once a recipient has met the grant conditions. [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]
- When a round starts issuing (`AmuletRules_MiningRound_StartIssuing`), it creates `UnclaimedDevelopmentFundCoupon {dso, amount}` with `dso` as signatory. `AmuletRules_MergeUnclaimedDevelopmentFundCoupons` merges these. [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/AmuletRules.daml]
- The fund manager runs `AmuletRules_AllocateDevelopmentFundCoupon`. The controller must equal `AmuletConfig.optDevelopmentFundManager` and must not be in `developmentFundManagerBlacklist`. If `minDevelopmentFundMintingDelay` is set, `mintAfter` is required. The choice creates `DevelopmentFundCoupon {dso, beneficiary, fundManager, amount, expiresAt, reason, mintAfter}`: signatory `dso`, observers `beneficiary` and `fundManager`. [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/AmuletRules.daml] [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/Amulet.daml]
- The beneficiary mints by passing `InputDevelopmentFundCoupon` as a transfer input, before `expiresAt` and after `mintAfter`. A code comment says the external-party transfer context "cannot be used with `DevelopmentFundCoupon` as of now". [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/AmuletRules.daml]
- `DevelopmentFundCoupon_Withdraw` (fundManager), `_Reject` (beneficiary), both before expiry, and `_DsoExpire` (dso, after expiry) each return the amount to an unclaimed coupon. [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/Amulet.daml]
- APIs: Scan `GET /v0/unclaimed-development-fund-coupons` lists only the unallocated pool. The validator wallet internal API (base `/api/validator`; for that validator's wallet users, not a public API) has `GET /v0/wallet/development-fund-coupons`, `POST .../allocate`, `GET .../history` (status `withdrawn|rejected|claimed|expired`) and `POST .../{contract_id}/withdraw`. [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml] [https://github.com/canton-network/splice/blob/main/apps/wallet/src/main/openapi/wallet-internal.yaml]

Privacy limits: Canton keeps transaction details private. Scan serves data from its SV node's participant, and for a private transaction "only the verdict information may be available". Repos, registries and Scan data are public; an app's own contracts and most ledger-level adoption claims are not. State what you could not verify. "Paid via" links point to a third-party explorer, not an official source. [https://github.com/canton-foundation/canton-dev-fund/blob/main/2026-2028-strategic-roadmap.md] [https://docs.sync.global/app_dev/scan_api/scan_bulk_data_api.html]

## 8. Volatility clauses and maintenance grants

- 6 months or less: milestones are in CC by default, and the recipient carries the price risk. Adjustments MAY be stipulated, at T&O discretion. Milestones 6 months or more in the future: the proposal MUST state how price volatility is handled. [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]
- Template wording: projects longer than 6 months use fixed CC with a re-evaluation at the 6-month mark. Projects under 6 months that run past 6 months because of Committee-requested scope changes must renegotiate their remaining milestones. [https://github.com/canton-foundation/canton-dev-fund/blob/main/proposals/_template.md]
- The contributor group asks whether core contributors could take over maintenance at the proposed funding. RFP 17 (SDKs) and RFP 19 (DPM components) explicitly require a maintenance plan. [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md] [https://github.com/canton-foundation/canton-dev-fund/blob/main/2026-2028-strategic-roadmap.md]
- Bugfix and bounty programs for the core OSS repos are not standing items. They need their own proposal with quarterly assessment. [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]

## 9. RFPs (Dev Fund 2.0)

- Window: September 2026 to September 2027. The target is 80% of the budget for RFP responses and up to 20% for individual initiatives, which must show strong demand and have a clear champion. A CIP that needs a technical implementation acts as its own RFP once the Super Validators approve it (for example CIP-0111). [https://github.com/canton-foundation/canton-dev-fund/blob/main/2026-2028-strategic-roadmap.md] [https://github.com/canton-foundation/canton-dev-fund/blob/main/rfps/README.md]
- There are 28 RFPs in 5 category folders:
  - `protocol-infrastructure-scalability-resilience`: RFP 1–7 (party hosting, app decentralization, app management, app HA, multi-synchronizer, Global Synchronizer resilience, validator onboarding).
  - `governance-identity-network-coordination`: RFP 8–10 (CC tokenomics, where a CIP is a co-requirement; governance automation; federated CNS).
  - `financial-markets-standards-verification`: RFP 11–13 (public verifiability, RWA standards, payments/DeFi).
  - `developer-experience-tooling-education`: RFP 14–20 (wallet/dApp tooling, training, Daml U256/bytes, language SDKs, SDLC, DPM components, indexers).
  - `security-assurance-incident-readiness`: RFP 21–28.
  [https://github.com/canton-foundation/canton-dev-fund/blob/main/2026-2028-strategic-roadmap.md]
- RFP 20 (indexers): proposals should not assume protocol metadata stays public; metadata exposed through the Mediator may change. They must state which data is node-local, application-provided or public, and how they work without involved-party metadata. [https://github.com/canton-foundation/canton-dev-fund/blob/main/2026-2028-strategic-roadmap.md]
- A published RFP does not guarantee funding. [https://github.com/canton-foundation/canton-dev-fund/blob/main/rfps/README.md]

## 10. AI policy (applies to milestone submissions and to reviews)

- The submitter is fully accountable and must be able to defend every claim: code, citations, budgets, milestones, acceptance criteria, adoption claims and security findings. "The AI wrote it" is not an answer.
- Submissions that look like unreviewed AI output can be closed without discussion. Signs: padding, references to things that do not exist, plausible but wrong claims, bot-style prose, security reports that do not reproduce. One concrete, verifiable correction comment is welcome after a closure.
- Reviewers must not post AI-generated feedback they have not read carefully and cannot defend.
- AI-assisted work does not have to be labelled, but contributors must answer honestly if asked.
[https://github.com/canton-foundation/canton-dev-fund/blob/main/AI_POLICY.md]

## 11. Review checklist for a delivery

Steps 1 and 2 are for a person: `read_page` does not open another issue, pull request or discussion of the Fund.

1. Load the proposal as merged plus every later PR editing its file. Use the latest criteria, deadlines and CC amounts.
2. Find all milestone issues for the grant (auto and manual titles) and read the full threads, including reviewer comments, staff comments and `git-vote` tables.
3. Map each acceptance criterion to evidence you can open: a repo, tag, package registry entry or public ledger data. A milestone written as adoption needs adoption evidence, not an artifact. Mark private ledger claims as not publicly verifiable.
4. Request the steps that show an item, such as the demo steps. The review runs the plain build and test commands of each repository without a request. Check that the README and docs match the code and the claims.
5. Check dates against the deadline, and the volatility clause if 6 months have passed.
6. For core-repo work, check whether the upstream PR is merged. Maintainers can block it.
7. For maintenance milestones, require evidence for the period: PRs, releases, issues handled.
8. Flag AI-policy signals: references that do not exist, unverifiable numbers, padded prose.
9. Vote status is not your verdict. Report it separately: open/passed/failed, turnout, staff statements about combined votes, payment comments.
