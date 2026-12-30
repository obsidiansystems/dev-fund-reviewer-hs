# Knowledge pack

The passes that judge the criteria read every file in `knowledge/canton/` as part of their system prompt. The pass that maps the report's evidence does not. This folder's sha256 is in each run's manifest, as `instructions.knowledge`, also for a run that called no model.

| File | What it covers |
|---|---|
| `canton-protocol-daml-basics.md` | Participants, synchronizers, parties and IDs, the Daml model, privacy, Ledger API v2, packages and upgrades, what a third party can check |
| `ledger-api-clients.md` | What the Ledger API asks of a client: its operations by transport, the change ID and deduplication, completions, offsets and resuming a stream, the active contract set and its offset, errors safe to retry, tokens |
| `global-synchronizer-splice-canton-coin.md` | Super Validators and validators, Canton Coin, the name service, the wallet, the token standard, the dApp API |
| `networks-and-tooling.md` | LocalNet, DevNet, TestNet and MainNet, telling which network evidence comes from, official SDKs and where they are published |
| `scan-api-verification.md` | Scan as a source: what it sees, access, ID formats, confirming that a cited update or party exists |
| `canton-dev-fund-process.md` | Roles, proposal and milestone lifecycle, delivery reports, acceptance, the AI policy |
| `milestone-verification-playbook-by-type.md` | How each kind of deliverable is checked, from the Fund's own closed milestones; for a client library or SDK, from the official docs |

## How it was made

Each file was researched by an AI assistant from official sources only (mostly docs.canton.network, the Canton and Splice repositories, docs.sync.global, the Fund's repository and the CIPs), with the source of every statement in square brackets: in its paragraph, list or table, or in the block right after it. What a file says of its own scope, and its guidance on how to check a claim, which follows from those statements, cite none. No test here checks that a new statement has a source. A second AI pass opened each cited source and corrected or removed what it could not confirm. A person still has to read the pack before it is used for any measured run.

Then the pack was cut to the agent's scope: traffic, rewards and Featured App activity are out of scope, and usage numbers (users, transactions, traffic) are listed for a person, not assessed. Examples from FTP's own milestones were removed. The playbook still names faults that reviewers found on milestones the bot was developed on, each with the number of its issue.

## Issues the playbook was built from

The playbook was written from these 35 closed milestone issues, so they are not used as held-out issues when the agent is measured: #200, #211, #215, #219, #220, #221, #241, #244, #272, #273, #274, #281, #286, #287, #312, #313, #388, #421, #435, #438, #446, #464, #468, #469, #476, #478, #529, #538, #539, #546, #554, #638, #648, #770, #789. It also uses 2 merged amendment pull requests: #414 (scope change for #286) and #750 (scope change for #211).

## Known gaps

Docs move: docs.digitalasset.com versioned links now return 404 and the Splice repository moved to github.com/canton-network/splice. SV Scan endpoints are IP-allowlisted; from an address that is not allowlisted they answer 403, so the Fund has to provide a Scan endpoint the workflow can read.
