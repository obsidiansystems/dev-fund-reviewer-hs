# Milestone verification playbook, by deliverable type

Purpose: how Dev Fund reviewers checked milestone deliveries per deliverable type, what failed, what passed, and what the agent should mark "can't verify" and ask for. Patterns come from closed milestone issues in canton-foundation/canton-dev-fund; `[#N]` means https://github.com/canton-foundation/canton-dev-fund/issues/N. A pattern seen in one issue is a precedent, not a rule. Section 3.11 is guidance drawn from the official docs, not from closed issues. Canton facts come from official docs and the Splice code (github.com/hyperledger-labs/splice redirects to github.com/canton-network/splice).

## 1. Process facts that affect a verdict

- The milestone issue body holds the acceptance criteria (AC), copied from the approved proposal ("Originally posted by…"). The grantee posts evidence as a comment. A scope amendment is a merged PR editing the proposal file (PR #750 for [#211], PR #414 for [#286]); the issue body may not be updated. Judge against the amended text and cite it.
- CIP-0100: AC must be ones "that can be evaluated by the tech & ops committee or the core contributor group". The committee "assesses this claim relative to the stated acceptance criteria" and, for a technical delivery, "should ask the contributor group for their assessment". "Grants are generally expected to be weighed towards adoption milestones". 5 voting members, 2 alternates, quorum of three. [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]
- "Adoption should be the primary indicator of success." [https://github.com/canton-foundation/canton-dev-fund/blob/main/Development%20Fund%20Proposal%20Review%20Process.md]
- Votes run on GitVote (`/vote`, `/check-vote`). Config: `pass_threshold: 51`, voters = team `tech-ops-voting`, `duration: 21d`. [https://github.com/canton-foundation/canton-dev-fund/blob/main/.github/.gitvote.yml] Yes votes are counted against all binding voters, so a missing vote counts as no: 2 yes and 3 not voted is 40%, "did not pass" [#200, #476].
- `gitvote/failed` is not a rejection. The Foundation has combined yes votes across rounds ("Combining both votes this is passes" [#638]; also [#476, #421]) and paid while the label stayed `failed`. The acceptance signal is a Foundation comment "Paid via <lighthouse.cantonloop.com/dev-fund/grant/…>" (or "payment complete via", "Paid as evidenced in"). A failed vote closed for amendment with no payment is not acceptance [#770]. A voter with a conflict of interest abstains and an alternate votes [#200, #546, #648].
- Some evidence goes to the committee only, by email, under partner confidentiality; the Foundation posts its assessment [#438]. Mark "can't verify: committee-only evidence", not "fail".
- The AI policy makes submitters answer for "adoption claims, and security findings"; submissions "referencing things that do not exist" may be closed. A dead link or missing artifact is a real finding. [https://github.com/canton-foundation/canton-dev-fund/blob/main/AI_POLICY.md]
- Payment chatter (party IDs, 10 CC test transfers, expired payments, price-adjustment requests) is not evidence of quality [#219, #221, #388]. Grants are paid as `DevelopmentFundCoupon` contracts (CIP-0082 emission): signatory `dso`, observers `beneficiary` and `fundManager`, fields `amount`, `expiresAt`, `reason`, optional `mintAfter`. The beneficiary mints; the fund manager can withdraw an unexpired coupon. [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/Amulet.daml] [https://github.com/canton-foundation/cips/blob/main/cip-0100/cip-0100.md]

## 2. Checks for every delivery

1. Map AC to evidence, one row per AC bullet. A row with no artifact in the report is not missing yet: look for it where it would stand.
2. Read the AC literally. "PR submitted" is not "PR merged". "MainNet or TestNet" means TestNet is enough [#438]. Reviewers passed a delivery meeting the literal wording (PR opened) and said future AC would be stricter, "e.g. merge of a PR" [#286]. When the AC required merges, they waited for them [#529, #287].
3. Open every link logged out. Check that it resolves; that it points to the right repo (GitHub autolinks bare `#N` to the current repo, which produced wrong-repo links [#287]); that content matches the claim; that listed files exist (a file the report cited was absent [#446]).
4. Dates: release or publish date on or before the day of the delivery report. A tag with no release has no date of GitHub's own.
5. Access: private LMS links stalled review until fixed [#200]. Repos under a personal account drew a "make a github org" recommendation, not a blocker [#446].
6. Third-party comments: who posts, and did they post commands and outputs or only praise? Whether they are affiliated is not assessed.

## 3. Playbook by type

### 3.1 Code, library or Daml package
- **A good report has:** repo and license, tag or SHA, file paths per AC row, exact build and test commands, expected output.
- **How reviewers checked:** fresh clone, build and tests (`dpm build --all`, `dpm test --package-root …` [#539]; `cargo test` [#554]; `go test` [#274]); compared test counts with the claim; read the code behind each AC row, for Daml the authorization and time logic.
- **Failures found:**
  - A dependency step failed, so the Daml build and tests could not run [#446].
  - Files named in the evidence were absent [#446].
  - A Daml choice trusted a caller-supplied date instead of ledger time [#446].
  - `daml.yaml` pinned an exact SDK version, and a reviewer on a newer dpm got `SDK_NOT_INSTALLED` [#789].
- **Canton facts:** `daml.yaml` pins the SDK version; `dpm install` installs it. "Your DAR files must be compiled with an SDK version compatible with the Canton version running on the target network." [https://docs.canton.network/sdks-tools/sdks/daml-sdk]
- **Checking a "CIP-56 compliant" claim:**
  - Six APIs: token metadata, holdings, transfer instruction, allocation, allocation request, allocation instruction. Each is an on-ledger Daml interface, optionally with an OpenAPI HTTP API. Registries may implement a subset (one not authoritative on Canton may skip holdings), so ask which. [https://github.com/canton-foundation/cips/blob/main/cip-0056/cip-0056.md]
  - Packages: `splice-api-token-{metadata,holding,transfer-instruction,allocation,allocation-request,allocation-instruction}-v1`. V2 packages exist for all but metadata and are being validated on a temporary Token Standard V2 DevNet. [https://github.com/canton-network/splice/tree/main/token-standard]
  - `HoldingView`: `owner`, `instrumentId` (`admin`, `id`), `amount`, `lock`, `meta`. [https://github.com/canton-network/splice/blob/main/token-standard/splice-api-token-holding-v1/daml/Splice/Api/Token/HoldingV1.daml]
  - Look for `interface instance` declarations and data-dependencies on these packages.
- **Accepted evidence:** reviewer-reproduced build and test output. Green CI on the tagged commit is the team's own CI (MS-CI), which shows which named jobs ran and alone supports no `met`.
- **Can't verify? Ask for:** tag or SHA, and a CI log showing node-dependent tests actually ran.

### 3.2 SDK or package publish (npm, crates.io, Go, PyPI, VS Code Marketplace, model hubs)
- **A good report has:** registry URL, exact version, publish date, install snippet.
- **How reviewers checked:** installed from the public registry into a clean project (`cargo add <crate>`, `npx create-<name>-app@latest`) [#554, #478], ran the quickstart, compared registry version and repo tag with the claim.
- **Failures found:** a VS Code extension needed sign-in plus manual approval [#546].
- **Accepted evidence:** registry page with the version dated on or before delivery, plus the reviewer's own install output.
- **Can't verify? Ask for:** exact version and publish timestamp.

### 3.3 Deployed service or app
- **A good report has:** URL, network (LocalNet, DevNet, TestNet, MainNet), deployed commit, demo steps, sample update IDs.
- **How reviewers checked:**
  - Used the app as a normal user with a real CIP-103 wallet [#478, #312].
  - Matched the commit the deployment reports against repo history [#478]. Splice apps expose `GET /version` (`version`, `commit_ts`). [https://github.com/canton-network/splice/blob/main/apps/common/src/main/openapi/common-external.yaml]
  - Probed public endpoints (`/health`, error paths).
  - Multi-party flows: checked DAR vetting on every participant (`dar list --vetting`) [#388].
- **Vetting fact:** via `VettedPackages` a participant's owner "must explicitly declare which packages they agree to run". [https://docs.canton.network/overview/reference/topology] A DAR vetted on one participant only broke minting to other parties [#388].
- **Checking a network claim:** `GET /v2/updates/{update_id}` gives `migration_id`, `record_time`, `synchronizer_id`; `GET /v0/events/{update_id}` gives `verdict.migration_id`, `verdict.domain_id`, `verdict.record_time`. [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml] **Privacy limit:** Scan holds only sub-transactions the DSO party sees; "any custom Daml app that does not interact with CC will be excluded". [https://docs.sync.global/app_dev/scan_api/index.html] For a wholly private transaction `/v0/events` has only verdict data and `/v2/updates` will not find it; that alone is not a failure.
- **Failures found:** wallet integration failing for the reviewer [#446].
- **Can't verify? Ask for:** a reviewer account or demo video, plus update IDs from the claimed network.

### 3.4 On-chain usage, traffic or transaction counts
- Usage numbers (users, transactions, traffic, downloads) are not assessed by the agent. Record the report line that states them as REPORT_TEXT, and give the item `cannot_verify` with USAGE_OR_AFFILIATION, citing that line, when the number is what the item is about and the report's own number is not below the one it asks for.
- You may still confirm that update IDs and parties cited as evidence exist, on which network and when: `GET /v2/updates/{update_id}`, then `GET /v0/events/{update_id}` for a private transaction (verdict only). [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]

### 3.5 Integration with another product, upstream contribution or CIP
- **A good report has:** PR URLs and state, approvals from the target repo's maintainers, CI status, CIP number and status.
- **How reviewers checked:** PR state, reviews and checks (`gh pr view`); for a CIP, its status (a cip-announce approval post was accepted [#435]); for "works with wallet X", connected wallet X.
- **Failures found:** a PR closed without merge still cited [#287]; PRs open when the AC required merges [#529]; a named adopter said it was not actively using the library [#272].
- **Accepted evidence:** a merged PR, or an open PR when the AC said "open" or "submit" [#286].
- **Can't verify? Ask for:** a public mirror or maintainer statement when evidence sits in private repos.

### 3.6 Documentation, research, design or training
- **A good report has:** hosted docs URL plus source commit; for research, method, data and reproduction steps.
- **How reviewers checked:** opened every page looking for 404s [#538]; followed the quickstart; domain experts corrected descriptions of Canton's privacy model [#200]; for a model benchmark, verified repo and model-card stats (the accepted report gave 95% confidence intervals and a file-level train/test split) [#546].
- **Failures found:** fragmented markdown instead of hosted docs [#446], course content reviewers could not open [#200].
- **Can't verify? Ask for:** reviewer access to a closed platform.

### 3.7 Audit or security
- **A good report has:** auditor, scope, audited commit, report, findings with severities, fix commits and releases.
- **How reviewers checked:** compared severities with the AC (e.g. no open critical or high) and confirmed fixes shipped. The README's Security Subcommittee "Reviews security-sensitive proposals" [https://github.com/canton-foundation/canton-dev-fund/blob/main/README.md]; a voter wanted evidence it accepted the audit scope and amount [#770].
- **Failures found:** a quote covering only off-chain components, then the audit moved to a later milestone [#770]; an internal, partly AI-run review offered while the independent audit was deferred, after reviewers asked the grantee to "make the affirmative case" that the code "exists, works, and is reasonably secure" [#446].
- **Can't verify? Ask for:** the report or auditor confirmation, plus the audited commit hash.

### 3.8 Community or adoption
- **A good report names each adopter**, gives their repository or public announcement, and has each adopter confirm on the issue.
- **Counts of users are usage numbers** (see 3.4). A count of named adopters or apps is not one: look each up in its own repository, pull requests or pages and in the comments on the issue.
- **About user counts:** platform accounts are not Canton parties; a wallet link without a signature challenge is self-asserted, not proof of control [#220].
- **Failures found:** endorsements without usage detail [#272].
- **Can't verify? Ask for:** a statement from the adopter on the issue, or a public commit or release by the adopter.

### 3.9 Performance or benchmarks
- **A good report has:** target metric, environment, run duration, configured values, logs or dashboards, baseline.
- **How reviewers checked** [#281]: AC asked for caps at or above target and a 24h sustained run; evidence was a cap value in a private SV config repo, and the vote covered only the first tier.
- **Can't verify:** private config repos, internal dashboards, screenshots only. Ask for a public excerpt or committee attestation.

### 3.10 Maintenance
- **A good report has:** the period, a line per committed SLA (green CI, open vulnerabilities, patch times, dependency bumps, PR response times), links to releases and PRs.
- **How reviewers checked:** approved annual maintenance quarterly, splitting the milestone into 2a–2d [#464]; a quarter was accepted after the previous one was documented [#648]. AC items to check: "No new features, no roadmap work, no API surface changes" [#464]; release-note funding tags where required [#421].
- **Can't verify? Do this:** recompute response times from the times on the pages of the pull requests, read with `read_page`.

### 3.11 Client library or SDK
- **Each named behaviour:** a behaviour an item names (compression, a circuit breaker, connection pooling, a heartbeat, a graceful shutdown) is traced on each transport the item names, in the code path that provides it, to what that path does in the case the behaviour is for, and held to `ledger-api-clients.md` for a Ledger API client and to the project's own README and docs. A function, type or setting of that name is not the behaviour.
- **Secrets:** where the project's own security notes say that secrets stay out of printed output (`__repr__` in Python, `toString` in Java) or out of logs, each type that holds one (an API key, a password, a webhook secret, and the objects that contain them) is checked for a generated or written form that prints it, and the code for log lines that do. The docs keep tokens out of environment variables exposed to logs. [https://docs.canton.network/appdev/modules/m7-security]
- **Helpers:** a cache, a connection pool or an export helper is checked by what its code does (when it drops an entry, how many connections it keeps open, which fields it writes), not by its name or the values it is given.

## 4. Scan usage notes

- `external` endpoints "will remain backward-compatible"; `internal` are "not guaranteed to be stable or backward-compatible"; `pre-alpha` is "highly unstable"; `deprecated` (for example `/v1/updates`) will be removed. [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- Base path `/api/scan`; `/v0/scans` lists each SV Scan's `publicUrl`. SV Scans are IP-allowlisted, and the Scan web UI "is not (yet) fully public". [https://docs.sync.global/validator_operator/validator_onboarding.html] If the agent cannot reach Scan, mark "can't verify on-chain", not "fail".
- Scan runs on SV nodes, and one Scan is one SV's view; `scan_request` reads only the Scan configured for this review. [https://docs.sync.global/app_dev/scan_api/index.html]
- Third-party explorers (such as the lighthouse links in payment comments) are not official sources.

## 5. Verdict wording

- **Pass:** every AC row has a public artifact the agent itself checked.
- **Fail or partial:** name the AC row and the missing or contradicting artifact.
- **Can't verify:** name the exact evidence that would settle it: a tag, update IDs, a registry version, an adopter statement or reviewer access.
