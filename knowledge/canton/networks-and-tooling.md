# Canton networks and tooling: reviewer reference

Snapshot date: 2026-10-15. Versions, migration IDs and hostnames change. Re-check the live dashboard before you rely on a number [https://docs.canton.network/shared/version-compatibility-dashboard]. docs.canton.network is the current docs site. docs.sync.global carries a "deprecated" banner that points to it [https://github.com/canton-network/splice/blob/main/docs/src/_templates/deprecated_banner.html].

## 1. The four environments

| | LocalNet | DevNet | TestNet | MainNet |
|---|---|---|---|---|
| Runs where | Docker Compose on one machine | SV-operated shared network | SV-operated shared network | SV-operated production (Global Synchronizer) |
| Who can join | Anyone, no onboarding | Any node whose egress IP is on the SV allowlist. The onboarding secret is self-generated | Tokenomics Committee approval to join MainNet, plus an allowlisted IP and an onboarding secret from the SV sponsor | Same as TestNet |
| Resets | You reset it | About every 3 months, plus unscheduled resets | Every 3–6 months, never at the same time as DevNet (the resets page says "roughly every 3 months" for both) | Never. The only network where data is always kept |
| Canton Coin (CC) | Simulated | Free via tap | Earned on the network or obtained from SVs | Real value |
| Upgrade order | n/a | First | Second | Last |
| Splice / Canton / migration ID (snapshot) | bundle version you chose | 0.9.1 / 3.6.1 / 1 | 0.9.0 / 3.6.1 / 1 | 0.8.4 / 3.5.19 / 4 |

Sources: [https://docs.canton.network/global-synchronizer/deployment/onboarding-process] [https://docs.canton.network/global-synchronizer/deployment/validator-network-resets] [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/testing/networks_and_usecases.rst] [https://docs.canton.network/appdev/modules/m5-deployment-progression] [https://docs.canton.network/shared/version-compatibility-dashboard]

- DevNet allows "self-featured applications, CC tapping, and validator node self-service onboarding" [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/testing/networks_and_usecases.rst]. DevNet activity costs nothing and proves no economic commitment.
- A reset requires a full redeployment and loses all node data. Node identities change, and you redeploy with migration ID 0 [https://docs.canton.network/global-synchronizer/deployment/validator-network-resets]. It follows that party IDs, contract IDs and update IDs from before a DevNet/TestNet reset are gone.
- SV upgrade types: Type 1 (backward-compatible) ships every Monday. Type 2 (Daml model changes) comes every few months, after a CIP and an on-chain vote. Type 3 (protocol change via Logical Synchronizer Upgrade) comes every 3–4 months [https://docs.canton.network/appdev/modules/m5-deployment-progression].
- The docs conflict on DevNet access. The onboarding page says an allowlisted IP plus a self-generated secret [https://docs.canton.network/global-synchronizer/deployment/onboarding-process]. The FAQ says "VPN + SV sponsorship" and "2-4 weeks" [https://docs.canton.network/appdev/faq]. Treat the onboarding page as normative.

## 2. Network fingerprints: which network does the evidence come from?

### Strongest fingerprint: the DSO party ID
"The DSO party ID is unique to every Splice network". It is a signatory or observer of most core Splice templates [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/scan_api/scan_cc_reference_data_api.rst]. Get it from Scan `GET /api/scan/v0/dso-party-id` or from a validator's `GET /api/validator/v0/scan-proxy/dso-party-id`. Its format is `DSO::1220…`. The docs show synchronizer IDs as `global-domain::1220…` [https://github.com/canton-network/splice/blob/main/docs/src/faq.rst]. Compare the `dso` field on the grantee's contracts with the DSO party ID of the network they claim. No official page lists the per-network values, so get the expected value yourself or from an operator you trust.

### Hostname patterns (weaker)
- MainNet Scan: `https://scan.sv-1.global.canton.network.sync.global`
- TestNet Scan: `https://scan.sv-1.test.global.canton.network.sync.global`
- DevNet Scan: `https://scan.sv-1.dev.global.canton.network.sync.global`
- Pattern in the docs: `scan.<sv-label>.<dev.|test.|(none)>global.canton.network.<sv-domain>`. SV app: `sv.`. Sequencers: `sequencer-<MIGRATION_ID>.`.

[https://docs.canton.network/shared/version-compatibility-dashboard] [https://github.com/canton-network/splice/blob/main/docs/src/conf.py]

Each SV picks its own hostname, for example `scan.sv.test.global.canton.network.tradeweb.com` or `scan.sv-2.test.global.canton.network.digitalasset.com` [https://docs.canton.network/global-synchronizer/deployment/onboarding-process]. The `dev.`/`test.` label is a documented convention. Nothing enforces it, and a hostname in a screenshot proves little. Use the SV URL (`sv.`) for onboarding and the Scan URL (`scan.`) for network data [https://docs.canton.network/appdev/faq].

### LocalNet / cn-quickstart fingerprints
- LocalNet runs 3 validators: `app-provider`, `app-user` and `sv`. The `sv` node controls the synchronizer that "simulates the Global Synchronizer" [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/testing/localnet.rst].
- Port prefixes: 2xxx = app-user, 3xxx = app-provider, 4xxx = sv. Suffixes: Ledger API `901`, participant admin `902`, validator admin `903`, JSON API `975` [same].
- UIs: `wallet.localhost:2000`, `wallet.localhost:3000`, `sv.localhost:4000`, `scan.localhost:4000`. Default wallet users: `app-user`, `app-provider`, `sv` [same].
- cn-quickstart adds `app-provider.localhost:3000`, `ans.localhost:2000|3000` and the registry `http://scan.localhost:4000/registry/...`. Its default auth mode is OAuth2, with a local Keycloak at `keycloak.localhost:8082` and tenants `AppProvider`/`AppUser`. The alternative is `shared-secret`. Since July 2, 2025 it "no longer connects to DevNet" [https://github.com/digital-asset/cn-quickstart/blob/main/README.md].
- Wallet SDK LocalNet defaults: `self_signed` auth, issuer `unsafe-auth`, client secret `unsafe`, `ledgerClientUrl` `http://localhost:2975` [https://docs.canton.network/sdks-tools/sdks/wallet-sdk/using-the-sdk/configuration].
- Caution: a Docker Compose validator connected to a real network also uses `.localhost` names: `wallet.localhost`, `ans.localhost`, `json-ledger-api.localhost:80`, `grpc-ledger-api.localhost:80`, with admin user `administrator`. Without `-a` it uses HMAC tokens with the secret `unsafe` [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_compose.rst] [https://github.com/canton-network/splice/blob/main/cluster/compose/validator/compose-disable-auth.yaml]. So `.localhost` or `unsafe` alone does not prove LocalNet. The `:2000/:3000/:4000` ports and the `app-user`/`app-provider`/`sv` users do.

### DevNet-only on-ledger choices
- The `Splice.AmuletRules:AmuletRules` template has a field `isDevNet : Bool`. Three choices `require "isDevNet flag is true"`. `AmuletRules_DevNet_Tap` mints CC, at most 100,000,000 per call, with reason "tapped DevNet faucet". `AmuletRules_DevNet_FeatureApp` lets any provider create a `FeaturedAppRight` for itself. `AmuletRules_Mint` is deprecated [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/AmuletRules.daml]. On TestNet, tap fails with that requirement error [https://docs.canton.network/appdev/faq].
- A transaction that contains these choices did not happen on MainNet. [https://github.com/canton-network/splice/blob/main/apps/validator/src/main/openapi/scan-proxy.yaml].

## 3. Validator access and setup

### Onboarding steps (each network)
1. Give the egress IP to your SV sponsor. Use one IP per network, a different one on each network. An SV-run VPN is an alternative for now.
2. Wait 2–7 days while the SVs adopt the allowlist.
3. Get an onboarding secret. It is one-time use and valid for 48 h. On DevNet you can generate it yourself, valid for 1 h: `curl -X POST <SPONSOR_SV_URL>/api/sv/v0/devnet/onboard/validator/prepare`.
4. Deploy with Docker Compose or Kubernetes.

TestNet/MainNet approval requests go through `https://sync.global/validator-request/`. Approvals of new validators are announced on `tokenomics-announce` (lists.sync.global).

[https://docs.canton.network/global-synchronizer/deployment/onboarding-process] [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/required_network_parameters.rst] [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_onboarding.rst]

### Deployment basics
- Docker Compose: `./start.sh -s "<SPONSOR_SV_URL>" -o "<ONBOARDING_SECRET>" -p "<party_hint>" -m "<MIGRATION_ID>" -w`. Add `-a` for OIDC auth. The default uses "highly insecure self-signed tokens" [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_compose.rst].
- Party hint format: `<organization>-<function>-<enumerator>`, for example `myCompany-myWallet-1`. It becomes the prefix of the validator operator party ID and cannot change [same].
- Kubernetes: Helm charts `splice-postgres`, `splice-participant` and `splice-validator` from `oci://ghcr.io/digital-asset/decentralized-canton-sync/helm` [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_helm.rst] [https://docs.canton.network/shared/version-compatibility-dashboard].
- Reference hardware [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_hardware_requirements.rst]:

| Use | CPU | Memory | DB CPU / memory / size |
|---|---|---|---|
| Laptop / minimal VM | 1 | 6 GB | 1 / 1 GB / 1 GB |
| Production validator, little activity | 2 | 8 GB | 2 / 4 GB / 10 GB |
| App provider, moderate activity | 2 | 16 GB | 2 / 4 GB / 100 GB |

- By default the node must reach at least 2/3 of the SV Scans and sequencers. A single trusted Scan/sequencer is possible, but it loses BFT guarantees [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_onboarding.rst].

### Identifier formats
- Party ID: `<hint>::<namespace fingerprint>`, for example `alice::f3d917...` [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_users.rst].
- Participant ID: `PAR::id::fingerprint`. A synchronizer member is `PAR::...` or `MED::...` [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml].
- Update ID: "globally unique across networks and synchronizers" [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst].
- An onboarded validator has a DSO-signed `Splice.ValidatorLicense:ValidatorLicense` contract. Its fields are `validator`, `sponsor` (deprecated), `dso`, `faucetState`, `metadata` {`lastUpdatedAt`, `version`, `contactPoint`} and `lastActiveAt`. `contactPoint` may be an email address or a Slack name, so do not republish it [https://github.com/canton-network/splice/blob/main/daml/splice-amulet/daml/Splice/ValidatorLicense.daml].

## 4. Wallet UIs

- **Splice Wallet UI** ships with every validator. Onboarding a user allocates a fresh party. The UI shows CC balance and holdings (UTXOs). It can send CC (transfer offers or one-step preapproved transfers), accept, reject or withdraw offers, show history, buy traffic and manage minting delegations. On DevNet, traffic top-up automation taps CC if the wallet lacks funds [https://docs.canton.network/overview/reference/splice-wallet-reference]. The legacy Splice transfer offers have been deprecated since splice-0.4.11 in favor of the Token Standard [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/validator_api/index.rst].
- The wallet HTTP APIs live at `/api/validator/v0/wallet/*`. `wallet-external.yaml` is stable. `wallet-internal.yaml` has no compatibility guarantee. Users are linked to parties with `POST /api/validator/v0/admin/users` [https://docs.canton.network/overview/reference/splice-wallet-reference] [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_users.rst].
- **Development Fund tab**: the Dev Fund (CIP-0082) accrues as `Splice.Amulet.UnclaimedDevelopmentFundCoupon`. The Development Fund Manager allocates `Splice.Amulet.DevelopmentFundCoupon` contracts to beneficiaries under CIP-0100. Beneficiaries collect them through wallet automation. If the manager withdraws a coupon, or it expires uncollected (SV automation), the amount goes back to an `UnclaimedDevelopmentFundCoupon`. Only the current manager can allocate. Beneficiaries can view their own coupons [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_development_fund.rst].
- **CNS UI**: served at `ans.` hostnames ("ans", not "cns") [https://github.com/canton-network/splice/blob/main/docs/src/validator_operator/validator_compose.rst].
- **Wallet Gateway**: a self-hosted server with a User UI and User API. It exposes the CIP-103 dApp API (JSON-RPC 2.0) and hands signing to a driver: participant, internal Ed25519, Fireblocks, Blockdaemon or Securosys. The browser-extension variant is "NOT IMPLEMENTED YET" [https://github.com/canton-network/wallet/blob/main/README.md].
- **Splice Portfolio**: a reference dApp UI over CIP-103. It is "not intended to function as a wallet or custody layer" [https://docs.canton.network/sdks-tools/development-tools/splice-portfolio/overview].

## 5. Official SDKs, libraries and where they are published

| Component | Artifact | Registry / location | Source |
|---|---|---|---|
| Daml SDK + `dpm` CLI | `dpm` (build, test, codegen-java, codegen-js, sandbox, studio, inspect-dar, publish) | `curl https://get.digitalasset.com/install/install.sh \| sh`; binaries at github.com/digital-asset/dpm/releases; components and DARs as OCI artifacts in `europe-docker.pkg.dev/da-images/public` (`dpm publish dar` pushes DARs to an OCI registry) | [https://docs.canton.network/sdks-tools/cli-tools/dpm] |
| Java Ledger API client | `com.daml:bindings-java` (package `com.daml.ledger.javaapi.data`) | Maven Central | [https://docs.canton.network/sdks-tools/language-bindings/java-client-libraries] [https://repo1.maven.org/maven2/com/daml/bindings-java/maven-metadata.xml] |
| JS/TS codegen runtime | `@daml/types` | npm | [https://docs.canton.network/sdks-tools/language-bindings/javascript] |
| Wallet SDK | `@canton-network/wallet-sdk` | npm | [https://github.com/canton-network/wallet/blob/main/README.md] |
| dApp SDK | `@canton-network/dapp-sdk` | npm | same |
| Wallet Gateway | `@canton-network/wallet-gateway-remote`; image `ghcr.io/digital-asset/wallet-gateway/docker/wallet-gateway:v<ver>` | npm, GHCR | same; [https://github.com/canton-network/splice/blob/main/cluster/compose/validator/.env] |
| Splice node | `<v>_splice-node.tar.gz`, `<v>_openapi.tar.gz`; images under `ghcr.io/digital-asset/decentralized-canton-sync/docker/` (`validator-app`, `canton-participant`, `wallet-web-ui`, `ans-web-ui`) | GitHub releases of digital-asset/decentralized-canton-sync, GHCR | [https://docs.canton.network/shared/version-compatibility-dashboard] [https://github.com/canton-network/splice/blob/main/cluster/compose/validator/compose.yaml] |
| Full-stack LocalNet example | cn-quickstart | github.com/digital-asset/cn-quickstart | [https://docs.canton.network/sdks-tools/overview] |

Notes:
- Repos have moved. `hyperledger-labs/splice` redirects to `github.com/canton-network/splice`, and `canton-network/wallet-gateway` redirects to `canton-network/wallet`. Old links are not a red flag.
- Registry snapshot (2026-10-15). On npm, `@canton-network/wallet-sdk` is 1.6.0, `dapp-sdk` 1.8.0 and `wallet-gateway-remote` 1.12.0, all with repository `canton-network/wallet` and maintainers that include `cantonfoundation` [https://registry.npmjs.org/@canton-network/wallet-sdk]. `@daml/types` is 3.6.2. `@daml/ledger` and `@daml/react` stop at 2.10.6 [https://registry.npmjs.org/@daml/ledger]. On Maven Central, `com.daml:bindings-java` is 3.6.2. The latest SDK from the installer is 3.6.0 [https://get.digitalasset.com/install/latest]. The dashboard lists Daml SDK 3.5.12 for MainNet.
- Java and TypeScript are the only official bindings. Python (dazl), Rust, Go and C#, and `@c7/ledger` / `@c7/react` (community replacements for `@daml/ledger`/`@daml/react`), are "not maintained or supported by Canton Network" [https://docs.canton.network/sdks-tools/language-bindings/community]. dazl's repo sits under github.com/digital-asset, so hosting under a DA org does not make something official. I found no official listing of Canton packages on PyPI, crates.io or Go modules.
- Ledger API: gRPC and JSON. In Canton 3.x the JSON API is served by the validator's participant [https://docs.canton.network/appdev/modules/m4-sdks-apis]. `GET /v2/version` identifies a JSON Ledger API. The validator app answers `GET <validator-api>/version` [https://docs.canton.network/sdks-tools/sdks/wallet-sdk/using-the-sdk/configuration].

How to verify a "published SDK/library" claim:
1. Run `npm view <pkg> versions time maintainers repository`, or read the Maven metadata, the OCI tag or the GitHub tags.
2. Confirm that `repository` points to the grantee's repo and that the tag matches the milestone commit.
3. Compare the targeted Canton/SDK version with the dashboard for the network the grantee claims.

## 6. Verifying "deployed / live on X"

What is public and what is not:
- Scan runs inside each SV node. Its update history holds only sub-transactions visible to the DSO party: CC transfers and governance. "Any custom Daml app that does not interact with CC will be excluded" [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/scan_api/index.rst].
- Exception: Scan `/v0/events` also records SV mediator verdicts. "If a transaction is private, only the verdict information may be available" (no payload). A verdict carries `update_id`, `migration_id`, `record_time`, `submitting_parties`, per-view `informees`/`confirming_parties`, a `traffic_summary` (bytes) and `app_activity_records` (CIP-0104). Verdicts pruned before Scan stored them cannot be recovered [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/scan_api/scan_bulk_data_api.rst]. `app_activity_records` is experimental. Older records wrongly counted SV-submitted transactions and were truncated [https://github.com/canton-network/splice/blob/main/docs/src/release_notes.rst].
- The Scan web UI is "not (yet) fully public". Laptop access needs an SV-run VPN or an allowlisted IP [https://docs.canton.network/global-synchronizer/deployment/onboarding-process]. Observed 2026-10-15: from a non-allowlisted IP, `/api/scan/version` and `/api/scan/v0/dso-sequencers` on all three `scan.sv-1.*sync.global` hosts returned HTTP 403.
- Paths below are relative to `https://<scan-host>/api/scan` [https://github.com/canton-network/splice/blob/main/apps/scan/src/main/openapi/scan.yaml]. Every validator also has a BFT scan proxy at `/api/validator/v0/scan-proxy/...`. It needs "any valid JWT" for that validator and covers only `dso`, `dso-party-id`, `amulet-rules`, `ans-rules`, `open-and-issuing-mining-rounds`, `featured-apps/{provider_party_id}`, `ans-entries*`, `transfer-preapprovals/by-party/{party}`, `transfer-command*`, `holdings/summary` (v1; v0 deprecated) and `unclaimed-development-fund-coupons`. It does not cover licenses, traffic, updates or events [https://github.com/canton-network/splice/blob/main/docs/src/app_dev/validator_api/index.rst] [https://github.com/canton-network/splice/blob/main/apps/validator/src/main/openapi/scan-proxy.yaml].

| Claim | Endpoint (tag) | What to compare |
|---|---|---|
| Which network | `GET /v0/dso-party-id` (external), `GET /v0/dso` (external) | `dso_party_id`; `amulet_rules.contract.payload.isDevNet` |
| Validator onboarded | `GET /v0/admin/validator/licenses?after=&limit=` (external; paged newest-first, no party filter) | `validator_licenses[].payload.validator`, `.metadata.version`, `.lastActiveAt` |
| Validator alive | `GET /v0/validators/validator-faucets?validator_ids=<party>` (external) | `validatorsReceivedFaucets[]`: `numRoundsCollected`, `numRoundsMissed`, `firstCollectedInRound`, `lastCollectedInRound` |
| Synchronizer ID | `GET /v0/dso-sequencers` (external) | `domainSequencers[].domainId` |
| Party hosting | `GET /v1/domains/{domain_id}/parties/{party_id}/participant-id` (external) | `participant_ids[]` (`PAR::...`) |
| CC-related transaction | `GET /v2/updates/{update_id}` (external) | found only if the DSO saw it |
| Any Global Synchronizer transaction | `GET /v0/events/{update_id}` (external) | verdict exists; `record_time`, `migration_id`, `submitting_parties` |
| CNS name / preapproval | `/v0/ans-entries/by-party/{party}` (external), `/v0/transfer-preapprovals/by-party/{party}` (internal) | ownership |

- On DevNet anyone can self-grant (b).

Third-party explorers are secondary evidence only. Their data and coverage are undocumented:
- `ccview.io` and CantonLoop Lighthouse show validator versions [https://docs.canton.network/appdev/faq].
- Proof Group's Cantonscan (`cantonscan.com`) shows CC balances, validator connections and a live activity feed [https://www.canton.network/canton-network-press-releases/proof-group-launches-first-ever-canton-block-explorer].

Privacy limits:
- Missing from Scan does not mean a custom app is not live. Private payloads are never public.
- A `TransferPreapproval` is visible only to the receiver, the receiver's validator operator and the SVs [https://docs.canton.network/overview/reference/splice-wallet-reference].

Evidence that does NOT prove a network deployment:
- Screenshots or logs with `:2000/:3000/:4000` localhost ports, `app-user`/`app-provider` users or `keycloak.localhost:8082`.
- Self-signed (`unsafe`) tokens. They show only that auth is off.
- A cn-quickstart run.
- DevNet tap balances, `AmuletRules_DevNet_*` choices.
- IDs from before a reset.

Minimum evidence to request for a "live on MainNet" claim:
- network name, Scan host used, and DSO party ID
- migration ID and synchronizer ID
- validator party ID and participant ID
- app provider party ID
- sample update IDs with timestamps
- DAR package name, version and package ID (`dpm inspect-dar`) [https://docs.canton.network/appdev/modules/m4-sdks-apis]
- for non-CC apps, participant-side exports (Ledger API or PQS)

Cross-check each item against the matching endpoint above and the current migration ID. Direct Scan access needs an allowlisted IP or VPN. The scan proxy needs a validator JWT.
