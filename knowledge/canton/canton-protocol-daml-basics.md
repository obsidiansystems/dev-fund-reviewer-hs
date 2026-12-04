# Canton protocol and Daml basics for milestone reviewers

Purpose: the protocol knowledge needed to check claims such as "deployed on MainNet" and "party X submitted Y". Usage numbers (users, transactions, traffic) are not assessed by the agent; they are listed for a person. Section 9 maps claims to possible evidence.

Source note (checked 2026-10-15): the current Canton, Daml and Splice docs are at docs.canton.network. Old versioned URLs such as `docs.digitalasset.com/overview/3.4/...` return 404; legacy docs live at `archived.docs.digitalasset.com`. docs.sync.global shows a banner saying the Splice doc site is deprecated. github.com/hyperledger-labs/splice redirects to github.com/canton-network/splice. A dead docs.digitalasset.com link signals an old link, not fabrication. Example IDs below are doc examples, not live values.

## 1. Components

- **Participant node / validator.** Hosts parties, stores their contracts, runs Daml, validates transactions, exposes the Ledger API. A Canton Network "validator" = participant node + validator process. [https://docs.canton.network/overview/understand/core-concepts]
- A validator stores only contracts where one of its hosted parties is a stakeholder. Its view (the Active Contract Set, ACS) is local and private. One validator can host many parties; one party can be hosted on several validators; a validator can connect to several synchronizers. [https://docs.canton.network/overview/understand/core-concepts]
- **The hosting validator sees all data of the parties it hosts.** Hosting is a trust relationship. [https://docs.canton.network/overview/understand/core-concepts]
- **Synchronizer** (older name: "domain"). Orders messages and coordinates commits. It does not validate contract contents and cannot decrypt payloads. Parts: **sequencer** (orders, timestamps, delivers encrypted messages) and **mediator** (aggregates confirmations, approves or rejects). [https://docs.canton.network/overview/reference/synchronizer-overview] Splice renamed "Domain" to "Synchronizer" (release notes, 2024-04-01). The old name survives in APIs and IDs (`/v0/domains/{domain_id}/...`, `global-domain::...`). [https://github.com/hyperledger-labs/splice/blob/main/docs/src/release_notes.rst] [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- All participant-mediator messages go through sequencers, which see only metadata (recipient lists, message sizes). A sequenced mediator commit verdict is final: no forks or reorgs. [https://docs.canton.network/overview/reference/canton-protocol-specification]
- **Global Synchronizer.** The decentralized synchronizer run by Super Validators: BFT sequencing (tolerates fewer than 1/3 faulty ordering nodes) and BFT-replicated mediators. Members accrue a limited free base traffic; additional traffic is bought with Canton Coin (CC). [https://docs.canton.network/overview/reference/synchronizer-overview] [https://docs.canton.network/overview/learn/two-layer-consensus] [https://docs.canton.network/overview/learn/multi-synchronizer]
- **Networks.** SVs run DevNet, TestNet and MainNet. DevNet allows CC tapping and self-service validator onboarding, but the validator's egress IP must still be on the SV allowlist. TestNet and MainNet require Tokenomics Committee approval, an onboarding secret from an SV sponsor and an allowlisted IP. TestNet mirrors MainNet configuration. MainNet is never reset. [https://docs.canton.network/appdev/modules/m5-networks-and-use-cases] [https://docs.canton.network/global-synchronizer/deployment/onboarding-process]
- DevNet and TestNet are reset on different dates: about every 3 months per the resets page; the onboarding page says TestNet every 3-6 months. A reset loses node data and changes node identities. [https://docs.canton.network/global-synchronizer/deployment/validator-network-resets] [https://docs.canton.network/global-synchronizer/deployment/onboarding-process]
- **Scan access is not open to everyone.** Doc SV-1 Scan base URLs: MainNet `https://scan.sv-1.global.canton.network.sync.global`, TestNet `https://scan.sv-1.test.global.canton.network.sync.global`, DevNet `https://scan.sv-1.dev.global.canton.network.sync.global`, API prefix `/api/scan`; `/v0/scans` lists the other SVs' Scans. SV endpoints are IP-allowlisted; the Scan web UI is not yet fully public (laptops need an SV-run VPN). A validator's scan proxy does BFT reads across SV Scans. [https://docs.canton.network/sdks-tools/api-reference/splice-scan-gs-connectivity-api] [https://docs.canton.network/global-synchronizer/deployment/onboarding-process] [https://docs.canton.network/sdks-tools/api-reference/splice-scan-api] On 2026-10-15 all three SV-1 URLs returned HTTP 403 to a non-allowlisted IP.

## 2. Identifier cheat sheet

| Item | Format / property | Source |
|---|---|---|
| Party ID | `<hint>::<fingerprint>`, e.g. `Alice::1220f2fe...b72`. Hint defaults to `party-${randomUUID}`. Suffix = fingerprint of the key that can authorize topology transactions for the party (its namespace). Treat as opaque. Sandbox party IDs change on restart. | [https://docs.canton.network/appdev/deep-dives/manage-daml-parties] |
| Participant ID | `PAR::<id>::<fingerprint>`. Mediator: `MED::<id>::<fingerprint>` | [https://docs.canton.network/openapi/splice/scan/scan.yaml] |
| Synchronizer ID | Doc example `global-domain::122084177677...` (reused for DevNet and TestNet). Live value: `domainId` in Scan `/v0/scans`. | [https://docs.canton.network/sdks-tools/api-reference/splice-scan-gs-connectivity-api] |
| DSO party | Doc example `DSO::122084177677...`; live value from Scan `/v0/dso-party-id`. | [https://docs.canton.network/openapi/splice/scan/scan.yaml] |
| Package ID | Unique per package; doc examples are 64 hex chars. The main package ID identifies a DAR. | [https://docs.canton.network/global-synchronizer/production-operations/manage-packages] [https://docs.canton.network/appdev/modules/m5-manage-daml-packages] |
| Template ID | `<packageId>:<Module>:<Template>`, or `#<package-name>:<Module>:<Template>` (by-package-name, SCU; matches all versions of that name) | [https://docs.canton.network/appdev/deep-dives/smart-contract-upgrade] |
| Contract ID | Equivalent to a UTxO output. Doc examples are long hex strings starting `00`. | [https://docs.canton.network/overview/reference/ledger-model-detailed] [https://docs.canton.network/sdks-tools/api-reference/splice-scan-bulk-data-api] |
| Update ID | Assigned by the server; the same ID lets stakeholders correlate their partial views of one transaction. On the Ledger API its lexicographic order is independent of ledger order. Scan examples: `1220` + 64 hex. | [https://docs.canton.network/overview/reference/ledger-model-detailed] [https://docs.canton.network/sdks-tools/api-reference/ledger-api-services] |
| Event ID | Scan: `<update_id>:<event_index>`, consistent across SV Scans but not equal to Ledger API node IDs, which can differ between participants. | [https://docs.canton.network/sdks-tools/api-reference/splice-scan-bulk-data-api] [https://docs.canton.network/reference/json-api-reference/post-v2eventsevents-by-contract-id] |
| Offset | Positive integer, meaningful only on its own participant. The same change has different offsets on different nodes. | [https://docs.canton.network/sdks-tools/api-reference/ledger-api-services] [https://docs.canton.network/reference/json-api-reference/post-v2updatesupdate-by-id] |
| Record / ledger time | Record time: assigned by the sequencer; use it to reconcile across parties. Ledger time: chosen at interpretation. No block height. | [https://docs.canton.network/sdks-tools/sdks/wallet-sdk/guides/finding-and-reading-data] |
| Migration ID (Scan) | Increments with each hard synchronizer migration. Record times of different migrations can overlap, so Scan history is keyed by (migration_id, record_time). | [https://docs.canton.network/sdks-tools/api-reference/splice-scan-bulk-data-api] |

## 3. Parties, namespaces and hosting

- A namespace is defined by a self-signed root `NamespaceDelegation`. By default a party is created in the **hosting participant's namespace**; it can also get its own namespace. [https://docs.canton.network/overview/reference/topology]
- Consequence: local parties allocated on one node share its fingerprint suffix. Docs example: `Alice::122091f5...` and `Bob::122091f5...` on one participant. [https://docs.canton.network/appdev/deep-dives/manage-daml-parties]
- **Local party:** at least one Submitting Participant Node (SPN); shares the namespace of one of them; the SPN signs for it. **External party:** own namespace and keys, no SPN, signs a hash of each transaction, needs at least one Confirming Participant Node (CPN). Flow: prepare (any participant connected to the synchronizer with the needed packages, via a user with `readAs`; it need not host the party), sign, execute (user with `actAs` or `executeAs`). [https://docs.canton.network/overview/reference/external-party]
- Hosting is the `PartyToParticipant` topology mapping: participants, permission (`Submission` ⊃ `Confirmation` ⊃ `Observation`) and a confirmation threshold. Party owner and participant must both authorize (one signature if the same key holder owns both). [https://docs.canton.network/overview/reference/topology] [https://docs.canton.network/overview/reference/external-party]
- Validators do not know which participant submitted a transaction; the Submission/Confirmation distinction is enforced only by the participant itself. [https://docs.canton.network/overview/reference/topology]
- Topology state (identities, keys, party hosting, vetted packages) is broadcast to **all members of a synchronizer**. [https://docs.canton.network/overview/reference/topology] [https://docs.canton.network/overview/reference/canton-protocol-specification]
- **Users** are local to one participant (with `actAs`/`readAs` rights); parties are network-wide. A user ID means nothing off that node. [https://docs.canton.network/appdev/deep-dives/manage-daml-parties]

## 4. Daml model

- A **template** defines contract data, parties (`signatory`, `observer`) and **choices**. Contracts are immutable: a state change archives one contract and creates another. [https://docs.canton.network/overview/understand/core-concepts]
- **Consuming** choices archive the contract; **nonconsuming** ones do not. `controller` names who may exercise. Stakeholders = signatories + observers. [https://docs.canton.network/overview/understand/core-concepts]
- Authorization: required authorizers of a Create are the signatories; of Exercise and Fetch, the actors. Requesters (`actAs`) authorize top-level actions. Inside an Exercise, the input contract's signatories plus the actors authorize the consequences. [https://docs.canton.network/overview/reference/ledger-model-detailed]
- **Interfaces** let templates expose a common API. CIP-56 (token standard) = Daml interfaces plus off-ledger registry HTTP APIs. Example interface ID: `#splice-api-token-holding-v1:Splice.Api.Token.HoldingV1:Holding`. Choices include `TransferFactory_Transfer`, `TransferInstruction_Accept`, `AllocationFactory_Allocate`. CC's template is `Amulet`. [https://docs.canton.network/overview/reference/cip-0056] The Splice repo also holds `-v2` token-standard packages, tested on a temporary single-SV "Token Standard V2 DevNet" reset weekly. [https://github.com/hyperledger-labs/splice/tree/main/token-standard]

## 5. Privacy model

- Transactions are split into **views**, each encrypted to the participants entitled to it. For parts they are not entitled to, participants see neither payload nor metadata such as involved parties. [https://docs.canton.network/overview/learn/privacy-model]
- **Informees:** Create: signatories and observers. Consuming Exercise: signatories, observers, actors, choice observers. Non-consuming Exercise: signatories, actors, choice observers. Fetch: signatories, actors. So contract observers do not see non-consuming exercises or fetches unless they are actors (or choice observers). [https://docs.canton.network/overview/reference/ledger-model-detailed]
- **Witnesses** of a node: informees of every subaction containing it. A party's projection holds only nodes it witnesses. Informees may not learn about witnesses of nodes therein. [https://docs.canton.network/overview/reference/ledger-model-detailed]
- **Divulgence:** witnesses can see contracts they are not stakeholders of. [https://docs.canton.network/overview/reference/ledger-model-detailed]
- **Explicit disclosure:** a stakeholder hands a contract (`created_event_blob`) off-ledger to a non-stakeholder to use as a command input. On by default; can be disabled per participant. [https://docs.canton.network/appdev/deep-dives/explicit-contract-disclosure]
- Validation is "Proof of Stakeholder": only affected stakeholders validate; non-stakeholders never see the transaction. [https://docs.canton.network/overview/learn/two-layer-consensus]
- **Scan sees almost none of this.** Scan subscribes to the SV participant as the DSO party and only observes sub-transactions involving it: CC transfers and governance. "any custom Daml app that does not interact with CC will be excluded." [https://docs.canton.network/sdks-tools/api-reference/splice-scan-api] A found update shows only the DSO's projection (inference).

## 6. Ledger API v2

- One service surface, two bindings: gRPC (HTTP/2, default port 5001; `dpm sandbox` uses 6865) and JSON (HTTP/1.1; port set by `http-ledger-api.port`, no built-in default, 7575 in sandbox and LocalNet docs). Both v2 in Canton 3.x, JWT auth. [https://docs.canton.network/sdks-tools/api-reference/ledger-api] [https://docs.canton.network/sdks-tools/api-reference/json-api] [https://docs.canton.network/sdks-tools/development-tools/sandbox]
- Services: command submission/completion, `InteractiveSubmissionService` (external signing), `UpdateService` (transactions, reassignments, topology), `StateService` (ACS at an offset), `EventQueryService`, party, user and package management, pruning. [https://docs.canton.network/sdks-tools/api-reference/ledger-api-services]
- Rights: reads need `canReadAs(p)` per party; submit needs `canActAs(p)`; `canExecuteAs(p)` allows prepare/execute without reads; `canReadAsAnyParty` reads data of every party on the node (meant for tools like PQS). `PartyManagementService` needs `participant_admin` (or `idp_admin`, except `GetParticipantId`); `PackageService` and ledger end are `public`. [https://docs.canton.network/appdev/deep-dives/authorization]
- Event queries return only events where a requesting party is a stakeholder. [https://docs.canton.network/sdks-tools/api-reference/ledger-api-services]
- JSON endpoints: `POST /v2/commands/submit-and-wait`, `POST /v2/state/active-contracts`, `GET /v2/state/ledger-end`, `POST /v2/interactive-submission/prepare` and `.../execute`. [https://docs.canton.network/sdks-tools/api-reference/json-api]
  - `POST /v2/updates/update-by-id` returns `UPDATE_NOT_FOUND` if the ID is unknown or all its events are filtered. [https://docs.canton.network/reference/json-api-reference/post-v2updatesupdate-by-id]
  - `GET /v2/parties` lists parties known to the node, local and remote (`isLocal`). Admin rights required. [https://docs.canton.network/reference/json-api-reference/get-v2parties] [https://docs.canton.network/appdev/deep-dives/authorization] (The Ledger API overview says party management sits under the Admin API in 3.x; the JSON reference still documents this endpoint.)
  - `POST /v2/package-vetting/list`: which participant vetted which packages on which synchronizer; any authenticated user may call it. [https://docs.canton.network/reference/json-api-reference/post-v2package-vettinglist]
  - `GET /v2/parties/participant-id` returns the node's participant ID (`participant_admin`). [https://docs.canton.network/reference/json-api-reference/get-v2partiesparticipant-id]

## 7. Packages, DARs and Smart Contract Upgrade (SCU)

- A package is compiled Daml-LF with a unique `package-id`. A DAR = one main package plus dependencies; the main package ID identifies the DAR. Every participant running the app loads the DARs itself; they are not shared. [https://docs.canton.network/global-synchronizer/production-operations/manage-packages]
- **Vetting.** DAR upload vets by default and publishes vetting to all connected synchronizers (`VettedPackages`). Packages referenced by active contracts cannot be unvetted (`TOPOLOGY_PACKAGE_ID_IN_USE`). Confirming and observing participants must have vetted the version the submitter uses, or the transaction is rejected. [https://docs.canton.network/global-synchronizer/production-operations/manage-packages] [https://docs.canton.network/overview/reference/topology] [https://docs.canton.network/appdev/deep-dives/smart-contract-upgrade]
- `dpm build` is deterministic: same source and SDK version give the same DAR. [https://docs.canton.network/appdev/modules/m7-package-management] Main package ID: `dpm damlc inspect-dar --json <file>.dar | jq '.main_package_id'`. [https://docs.canton.network/appdev/modules/m5-manage-daml-packages]
- **SCU.** Packages with the same `name` (`daml.yaml`) form one upgrade line; compatibility is checked at compile time, DAR upload and runtime.
  - Allowed: new `Optional` fields at the end, new variant/enum constructors at the end, new choices, changed choice bodies or controllers, new `Optional` choice parameters.
  - Not allowed: renamed templates or modules, removed fields, changed field types, signatory/observer results that differ for existing contracts, changed interface definitions.
  - Re-uploading the same name/version with different content is rejected (`KNOWN_DAR_VERSION`); a mistake can only be superseded by a newer version. SCU docs say an uploaded DAR cannot be safely removed; manage-packages documents removal only once unvetted and unused.
  - Commands by package name resolve to the most recent uploaded version unless a package preference is set.
  [https://docs.canton.network/appdev/deep-dives/smart-contract-upgrade] [https://docs.canton.network/global-synchronizer/production-operations/manage-packages]

## 8. Tooling

- **Daml SDK:** compiler, Daml Script runner, Canton Sandbox, Java/TypeScript codegen, installed and driven by **dpm** (`dpm new`, `build`, `test`, `sandbox`, `codegen-js`, `codegen-java`). [https://docs.canton.network/sdks-tools/sdks/daml-sdk]
- dpm replaces the old `daml` assistant. `daml.yaml` holds `sdk-version`, `name`, `version`, `source`, `dependencies`; doc examples use 3.5.x. [https://docs.canton.network/sdks-tools/cli-tools/dpm]
- **PQS:** sidecar that projects one validator's update stream into PostgreSQL, with party and template filters; run via `dpm pqs` or a Docker image. SQL uses package names (`active('pkg:Mod:T')`) and returns `package_id`. [https://docs.canton.network/sdks-tools/development-tools/pqs] [https://docs.canton.network/appdev/deep-dives/smart-contract-upgrade] A PQS export produced by the grantee is the grantee's own data, not independent evidence (inference).
- **Sandbox** (`dpm sandbox`): one participant on a local synchronizer. **LocalNet** (cn-quickstart): Docker Compose with SV, app-provider and app-user validators, its own synchronizer and its **own wallet, SV and Scan UIs**. LocalNet Scan pages and IDs are not network evidence; check the synchronizer ID on any claimed update against the live network's Scan. [https://docs.canton.network/sdks-tools/development-tools/localnet] [https://docs.canton.network/sdks-tools/development-tools/sandbox]

## 9. What can be checked, by whom


**Access levels:**
- (A) Anyone with Scan access (allowlisted IP, SV VPN, or a validator's scan proxy).
- (B) A reviewer with a Ledger API user on a validator connected to the same synchronizer. Party listing needs admin rights there.
- (C) Only stakeholders, or someone the grantee gives read rights (`canReadAs`/`canReadAsAnyParty`), or the grantee's own exports.

| Claim | Evidence that can exist | Access |
|---|---|---|
| "DAR deployed on MainNet" | Rebuild with the same SDK version and compare main package IDs. Then `POST /v2/package-vetting/list` on a MainNet validator for that package and the grantee's participant ID. Vetting shows readiness, not usage. Scan has no vetting endpoint. | B |
| "Party X exists / is hosted by Y" | Scan `GET /v1/domains/{sync_id}/parties/{party}/participant-id` → `participant_ids` (`PAR::...`); `/v0` fails for multi-hosted parties. Or `GET /v2/parties` with admin rights. | A, B |
| "Update U happened" | Scan `GET /v2/updates/{update_id}` finds it only if the DSO was involved (e.g. a CC transfer); otherwise read access is needed. | A or C |
| "CIP-56 compliant" | DAR depends on `splice-api-token-*` packages and implements the interfaces (`Holding`, `TransferFactory`, ...). Inspect the DAR and source. | Anyone with the DAR |

Table sources: [https://docs.canton.network/reference/json-api-reference/post-v2package-vettinglist] [https://docs.canton.network/openapi/splice/scan/scan.yaml] [https://docs.canton.network/sdks-tools/api-reference/splice-scan-api] [https://docs.canton.network/global-synchronizer/production-operations/manage-packages] [https://docs.canton.network/reference/json-api-reference/post-v2updatesupdate-by-id] The "unaffiliated users" row is an inference from section 3, not a documented rule.

**Cannot be verified by a non-stakeholder:**
- contract payloads and choice exercises
- which node submitted a non-CC transaction
- per-party activity counts
- any offset-based claim (offsets are participant-local)

Pruned history is gone even for parties with read rights; ask for evidence before the grantee prunes. [https://docs.canton.network/sdks-tools/api-reference/ledger-api-services]

**Red flags:**
- "User" parties share the operator's fingerprint suffix.
- Evidence only as offsets.
- A claimed CC-related update ID that Scan cannot find.
- A rebuilt package ID that differs from the claimed one.
- DevNet/TestNet IDs offered as MainNet proof.
- LocalNet or Sandbox screenshots offered as network proof.
- "Visible on Scan" claims for app logic that never touches CC.
