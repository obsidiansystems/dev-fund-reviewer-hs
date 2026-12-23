# Scan API as a verification tool

Scope for the reviewer agent: Scan is used only to confirm that update IDs and parties cited as evidence exist, and when. The agent does not count usage, transactions or traffic; those numbers are listed for a person.

Spec checked: `apps/scan/src/main/openapi/scan.yaml` on `main` of hyperledger-labs/splice (the repo now redirects to canton-network/splice; last spec commit 2026-10-15). `main` is ahead of MainNet; items marked "unreleased" are in `main` only. A 404 can mean that Scan is older than the endpoint, or newer (0.9.0 removed endpoints). [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]

## 1. What Scan is and what it can see

- Scan is an app that runs on every Super Validator (SV) node. It stores the transaction history and the active contract set (ACS) as SVs see them, plus reference data. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/index.rst]
- Scan subscribes to the SV participant as the DSO party. It sees only sub-transactions that involve the DSO party: Canton Coin (CC) transfers and governance operations. A custom Daml app that does not touch CC is excluded. For a transaction that does touch the DSO, the update shows only the DSO-visible part. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/index.rst] [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst]
- Scan also stores mediator **verdicts**. For a wholly private transaction, Scan returns only the verdict: update_id, record time, submitting parties and participant, informees and confirming parties per view, and the result. No templates, payloads or amounts. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst] [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- Every SV runs its own Scan (at most one per SV per synchronizer). A single Scan is one SV's view, and `scan_request` reads only the Scan configured for this review. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/index.rst] [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- Scan backfills history from other SVs, so it can serve updates from network genesis. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst]
- Stability tags: `external` = public and backward-compatible; `internal` = no stability guarantee; `deprecated` = will be removed; `pre-alpha` = do not use (e.g. `/v0/history/bulk/*`). [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]

## 2. Base URLs and access

- Base path is `/api/scan`, e.g. `<scan-host>/api/scan/v2/updates`. [https://docs.sync.global/app_dev/scan_api/scan_bulk_data_api.html]
- Docs use the GSF SV-1 Scan as example host: `https://scan.sv-1.<prefix>global.canton.network.sync.global`, prefix empty for `main`, `<cluster>.` otherwise. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/conf.py] [https://github.com/hyperledger-labs/splice/blob/main/cluster/images/docs/docker-entrypoint.sh] Deployed values: docs.sync.global = `main`/""; docs.test.sync.global = `test`/"test."; docs.dev.sync.global = `dev`/"dev.". [https://docs.sync.global/_static/script.js] [https://docs.test.sync.global/_static/script.js] [https://docs.dev.sync.global/_static/script.js] Hosts:
  - MainNet: `https://scan.sv-1.global.canton.network.sync.global/api/scan`
  - TestNet: `https://scan.sv-1.test.global.canton.network.sync.global/api/scan`
  - DevNet: `https://scan.sv-1.dev.global.canton.network.sync.global/api/scan`
- Access is IP-allowlisted. SVs keep allowlists of validator egress IPs; on all three networks a validator's egress IP must be listed. Docs check access by querying each Scan's `/api/scan/version` from that IP. The Scan web UI is "not (yet) fully public"; from a laptop you need an SV-operated VPN. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/validator_operator/validator_onboarding.rst] On 2026-10-15 all three hosts returned HTTP 403 to a non-allowlisted IP (direct observation). No fully public official Scan endpoint was found.
- Every validator node has a scan proxy at `/api/validator/v0/scan-proxy/...` (v1 holdings summary: `/api/validator/v1/scan-proxy/holdings/summary`). It needs any valid JWT for that validator. On a validator it broadcasts to several SV Scans and returns the consensus; on an SV node it only forwards to its own Scan. It proxies a subset: dso-party-id, dso, open-and-issuing-mining-rounds, amulet-rules, ans-entries (three forms), ans-rules, transfer-preapprovals/by-party, transfer-command-counter, transfer-command/status, holdings/summary (v0 deprecated, v1), unclaimed-development-fund-coupons. It does **not** proxy `/v2/updates`, `/v0/events`, ACS snapshots, traffic-status or party-to-participant. [https://github.com/hyperledger-labs/splice/blob/main/apps/validator/src/main/openapi/scan-proxy.yaml] [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/validator_api/index.rst]
- Since 0.7.4 Scan has a global HTTP rate limiter, per-client-IP limiting (on by default) and a sustained-window limit. Values are unconfirmed. [https://docs.canton.network/global-synchronizer/release-notes/splice]
- docs.sync.global shows a "deprecated" banner pointing to docs.canton.network. Some pages there still show removed `/v0/state/acs` and `/v0/holdings/state` examples; do not copy them. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/_templates/deprecated_banner.html] [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_aggregates_api.rst]

## 3. ID formats

- Party ID: `hint::fingerprint`, e.g. `DSO::1220…`. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst] Member IDs: participant `PAR::id::fingerprint`, mediator `MED::id::fingerprint`. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- `verdict.submitting_participant_uid` is the participant UID **without** the `PAR::` prefix (`id::fingerprint`). Prepend `PAR::` before comparing with participant IDs. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/scala/org/lfdecentralizedtrust/splice/scan/store/db/DbScanRewardsReferenceStore.scala]
- Synchronizer ID: `global-domain::1220…`. update_id: hex string such as `1220e04f…`, unique across networks and synchronizers. Event ID: `<update_id>:<index>`, the same on every SV (differs from a participant's Ledger API index). Template ID in responses: `<package-id>:Module:Entity`; the `/v2/state/acs` filter uses `<package-name>:Module:Entity` instead. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst] [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- `migration_id` goes up by one at every hard synchronizer migration. Within one migration and synchronizer, record time strictly increases; across migrations it can overlap. History is ordered by `(migration_id, record_time)`. With logical synchronizer upgrades, `/v0/dso-sequencers` can report `migrationId = -1` plus `synchronizerSerial`. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml] [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst]

## 4. Endpoints for verification

### Updates (only what the DSO sees)
- An update is a transaction (`update_id, migration_id, workflow_id, record_time, synchronizer_id, effective_at, root_event_ids, events_by_id`, optional `external_transaction_hash`) or a reassignment (`update_id, offset, record_time, event`; `offset` differs between SVs). Docs say reassignments can be ignored for now. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml] [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst]
- `GET /v2/updates/{update_id}` (external). 404 if this Scan does not have it. BFT-safe. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- `GET /v2/updates/hash/{hash}`: finds an update by the external transaction hash of an externally signed transaction. **Not always BFT-safe**: a Scan that started indexing hashes later returns 404. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- Event fields. `created_event`: `event_id, contract_id, template_id, package_name, create_arguments, created_at, signatories, observers`. `exercised_event`: also `choice, choice_argument, exercise_result, child_event_ids, consuming, acting_parties`, optional `interface_id`. Walk `root_event_ids` in order, then `child_event_ids` in preorder; `events_by_id` keys are sorted for display, not execution order. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml] [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst]
- `/v1/updates*` and `/v0/updates*` are deprecated. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]

### Events (updates + verdicts)
- `GET /v0/events/{update_id}`: one event, which may carry `update` and `verdict`. `GET /v0/events/latest-record-time`: latest record time `/v0/events` can serve (added in 0.9.0). [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml] [https://docs.canton.network/global-synchronizer/release-notes/splice]
- `verdict`: `update_id, migration_id, domain_id, record_time, finalization_time` (can differ between Scans), `submitting_parties[]`, `submitting_participant_uid`, `verdict_result` (`VERDICT_RESULT_ACCEPTED|REJECTED|UNSPECIFIED`), `mediator_group`, `transaction_views {views[{view_id, informees[], confirming_parties[{parties[], threshold}], sub_views[], view_hash}], root_views[]}`. `view_hash` is empty for older data. Verdicts are deduplicated by update_id. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- Coverage gaps. Mediators prune verdicts; Scan keeps what it ingested but cannot recover pruned data. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst]

### Party hosting
- `GET /v1/domains/{domain_id}/parties/{party_id}/participant-id` returns `participant_ids[]` and supports multi-hosted parties. v0 fails if there is more than one mapping. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]

### DSO, ANS and the list of Scans
- `GET /v0/dso`: `sv_user, sv_party_id, dso_party_id, voting_threshold, latest_mining_round, amulet_rules, dso_rules, sv_node_states[]`, optional `initial_round`. `GET /v0/dso-party-id`: `{dso_party_id}`. [https://github.com/hyperledger-labs/splice/blob/main/apps/common/src/main/openapi/common-internal.yaml]
- ANS: `GET /v0/ans-entries/by-party/{party}`, `/v0/ans-entries/by-name/{name}`. Entry: `contract_id` (absent/null for DSO-provided entries), `user, name, url, description, expires_at`. [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]
- `GET /v0/scans`: `publicUrl` and `svName` per synchronizer. `GET /v0/dso-sequencers`: `migrationId` (or `synchronizerSerial`) per sequencer. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_global_synchronizer_connectivity_api.rst] [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]

## 5. Procedures

**A. Does update ID X exist, and when?**
1. `GET /v2/updates/{X}`. 200 = the DSO saw part of it. Read `record_time` (when sequenced), `migration_id`, `synchronizer_id`.
2. On 404, `GET /v0/events/{X}`. Verdict only = private transaction. Check `verdict_result` (REJECTED = not committed), `record_time`, `submitting_parties`, `transaction_views.views[].informees`.
3. 404 on both: wrong network; not an update ID (contract ID, command ID, participant offset); a time before verdict ingestion or already pruned; or a lagging Scan (compare `/v0/events/latest-record-time`). [https://github.com/hyperledger-labs/splice/blob/main/apps/scan/src/main/openapi/scan.yaml] [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst]

## 6. What Scan cannot answer

- Content (templates, arguments, amounts) of transactions where the DSO is not involved, e.g. app workflows and non-CC token transfers. Only verdict metadata is available. [https://github.com/hyperledger-labs/splice/blob/main/docs/src/app_dev/scan_api/index.rst]
- Off-ledger claims: users, API calls, downloads, GitHub activity.
- Verdicts pruned before ingestion. [https://docs.canton.network/global-synchronizer/release-notes/splice]
- Anything without access: Scan is allowlisted, and the scan proxy needs a validator JWT.
- Which real-world entity is behind a party ID. Party hints are self-chosen; ANS names are only as reliable as their owner.
