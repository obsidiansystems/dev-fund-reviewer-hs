# Global Synchronizer, Splice and Canton Coin: mechanics and public evidence

Scope for the reviewer agent: traffic, rewards and Featured App activity are out of scope; usage numbers are listed for a person, not assessed.

Checked 2026-10-16. Latest Splice release is 0.9.2, on Canton 3.6.2 [https://docs.canton.network/global-synchronizer/release-notes/splice]. The docs' traffic page labels its tabs DevNet (0.9.1), TestNet (0.9.0), MainNet (0.8.4); 0.9.x changes may not be on MainNet [https://docs.canton.network/global-synchronizer/deployment/synchronizer-traffic]. docs.sync.global and docs.dev.sync.global are marked deprecated (0.6.6-era snapshots) [https://docs.sync.global/overview/overview.html]. github.com/hyperledger-labs/splice redirects (HTTP 301) to github.com/canton-network/splice.

## 1. Actors and identifiers

- **Global Synchronizer (GS):** one synchronizer instance (BFT sequencers and mediators) run by Super Validators; not a separate blockchain or storage layer [https://docs.canton.network/overview/understand/global-synchronizer]. 2/3-majority BFT for ordering and confirmation; BFT majority votes for governance [https://docs.sync.global/overview/overview.html].
- **ID formats:**
  - Party: `name::fingerprint` (fingerprint = namespace) [https://docs.canton.network/overview/understand/glossary]. Participants create parties in their own namespace by default; a party with its own namespace can be hosted anywhere [https://docs.canton.network/global-synchronizer/deployment/identity-management].
  - Sequencer member: `PAR::id::fingerprint` (participant) or `MED::id::fingerprint` (mediator) [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml].
  - Synchronizer ID, e.g. `global-domain::1220...` [https://docs.canton.network/sdks-tools/api-reference/splice-scan-current-state-api].
  - DSO party `DSO::1220...`, unique per network; `GET /v0/dso-party-id` [https://docs.canton.network/sdks-tools/api-reference/splice-scan-cc-reference-data-api].
- **Networks:** LocalNet, DevNet (VPN + SV sponsor), TestNet, MainNet. DevNet/TestNet CC is faucet test CC; only MainNet CC has value. The same SVs run all three [https://docs.canton.network/overview/understand/global-synchronizer].

## 2. Canton Coin (Amulet)

- CC is "Amulet" in Daml. UTXO model: each coin is an `Amulet` or `LockedAmulet` contract. Max 100 inputs per transfer (`transferConfig.maxNumInputs`) [https://docs.canton.network/overview/reference/splice-wallet-reference] [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/AmuletConfig.daml].
- **Price:** `amuletPrice` (USD per CC) is stored on each `OpenMiningRound`; it is the median of the values SVs publish [https://docs.canton.network/sdks-tools/api-reference/splice-scan-current-state-api] [https://docs.canton.network/overview/reference/sv-governance-reference]. Scan serves votes at `GET /v0/amulet-price/votes` (tagged internal) [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml].

## 7. Canton Name Service (CNS = ANS in code)

- **Names:** `<name>.unverified.cns`; "unverified" means no identity check. The DSO entry is `dso.cns` [https://docs.canton.network/overview/reference/canton-name-service].
- **Contracts** (package `splice-amulet-name-service`): `AnsRules`, `AnsEntryContext`, `AnsEntry` (`expiresAt`); signed by DSO and owner.
- **Fees:** paid in CC to the DSO and burned via `AnsEntryContext_CollectInitialEntryPayment` / `AnsEntryContext_CollectEntryRenewalPayment`.
- **Lookups (public Scan; also scan-proxy):** `GET /v0/ans-entries/by-name/{name}`, `/by-party/{party}`, `?name_prefix=` [https://docs.canton.network/overview/reference/canton-name-service].

## 8. Splice wallet

- `TransferCommand` (including the external-party `transfer-preapproval/prepare-send` and `submit-send` endpoints) was disabled by default in 0.7.0 and removed in 0.8.0 (re-listed in 0.9.0). Use token-standard transfers [https://docs.canton.network/global-synchronizer/release-notes/splice].

## 9. Token standard

- **CIP-0056 (Final):** six APIs, each a Daml interface plus an optional off-ledger HTTP API: token metadata, holdings, transfer instruction, allocation, allocation request, allocation instruction [https://github.com/canton-foundation/cips/blob/main/cip-0056/cip-0056.md].
- **Key names** [https://docs.canton.network/overview/reference/cip-0056]:
  - `Holding` (`owner`, `instrumentId{admin,id}`, `amount`, `lock`, `meta`), e.g. `#splice-api-token-holding-v1:Splice.Api.Token.HoldingV1:Holding`
  - `TransferFactory_Transfer`; `TransferInstruction_Accept`, `_Reject`, `_Withdraw`
  - `AllocationFactory_Allocate`; `Allocation_ExecuteTransfer`, `_Cancel`, `_Withdraw`
  - metadata key `splice.lfdecentralizedtrust.org/tx-kind`
  - The standard does not require auth on registry HTTP APIs.
- **"CIP-56 compliant":** registries "can in principle freely choose" which of their five APIs to implement but should implement all; registries whose records live off Canton may skip holdings [https://github.com/canton-foundation/cips/blob/main/cip-0056/cip-0056.md]. No certification body or conformance suite was found (unconfirmed).
- **CIP-0107 (Final, approved 2026-03-10):** 24h prepare-to-submit delay for CC end-user transactions; the CIP says this makes CC fully compliant with the token standard [https://github.com/canton-foundation/cips/blob/main/cip-0107/cip-0107.md].
- **CIP-0112, Token Standard V2 (Approved 2026-06-12):** `splice-api-token-*-v2` packages (no metadata-v2) plus `splice-api-token-transfer-events-v2`; accounts, configurable executors, batch settlement, committed allocations, `EventLog`; "a high level of backward compatibility" [https://github.com/canton-foundation/cips/blob/main/cip-0112/cip-0112.md]. Splice 0.6.11 shipped V2 and the Amulet implementation [https://docs.canton.network/global-synchronizer/release-notes/splice]. The docs still call CIP-0056 "the current deployed standard" [https://docs.canton.network/overview/reference/cip-0056].

## 10. CIP-0103 dApp API

- **Status:** "Active" (approved 2026-01-29) in the CIP file, "Approved" in the README. Vendor-neutral JSON-RPC API between dApps and wallets, modeled on EIP-1193 [https://github.com/canton-foundation/cips/blob/main/cip-0103/cip-0103.md].
- **Methods:** `connect`, `disconnect`, `isConnected`, `status`, `getActiveNetwork`, `listAccounts`, `getPrimaryAccount`, `signMessage`, `prepareExecute`, `ledgerApi`. **Events:** `accountsChanged`, `statusChanged`, `txChanged` (async adds `connected`). The async variant for remote wallets returns `userUrl`s. **Errors:** 4001, 4100, 4200, 4900, 4901, -32603 [https://github.com/canton-foundation/cips/blob/main/cip-0103/cip-0103.md].

## 11. Verification cookbook

**Scan scope, privacy and access**

- Scan reads as the DSO party: it sees CC transfers, CNS and governance; custom Daml transactions that never touch CC are excluded [https://docs.canton.network/sdks-tools/api-reference/splice-scan-api].
- For private transactions `POST /v0/events` may return only the mediator verdict: `update_id`, `migration_id`, `domain_id`, `record_time`, `finalization_time`, `submitting_parties`, `submitting_participant_uid`, `verdict_result` (`VERDICT_RESULT_ACCEPTED` / `_REJECTED` / `_UNSPECIFIED`), `mediator_group`, `transaction_views{views[{view_id, informees, confirming_parties[{parties, threshold}], sub_views, view_hash}], root_views}`. Party IDs and the submitting node are public; payloads, templates and amounts are not. Verdicts pruned by the mediator before Scan ingested them are lost. No party filter: page by (`migration_id`, `record_time`), max 1000 [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml] [https://docs.canton.network/sdks-tools/api-reference/splice-scan-bulk-data-api].

**Claims and checks**

| Claim | Check |
|---|---|
| "Live on MainNet" | Using the MainNet synchronizer ID, `GET /v1/domains/{domain_id}/parties/{party_id}/participant-id` returns `participant_ids`. `/v0/events` shows accepted verdicts with the party in `submitting_parties` and `record_time` in the period. DevNet/TestNet IDs do not count. |
| "CIP-56 compliant" | Ask which registry APIs are served and call them. Holdings are visible only to stakeholders: test with your own party by receiving a transfer and completing `TransferInstruction_Accept`. |
| "CNS name" | `/v0/ans-entries/by-name/{name}`: `user` matches, `expires_at` in the future. |

## 12. Pitfalls

- Record times can overlap across hard-migration `migration_id`s. Page Scan history by (`migration_id`, `record_time`) [https://docs.canton.network/sdks-tools/api-reference/splice-scan-bulk-data-api].
