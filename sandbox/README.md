# The test host

The test host builds and tests the code that a milestone delivers. It then signs the result, so that the other jobs of a review can trust it.

The host is a single Linux machine. It runs one service, `dfreview-host`, and it runs the builds and tests in Docker containers isolated with gVisor.

The host holds exactly one secret: the Ed25519 key that it signs results with. It holds no GitHub credential and has no access to the model.

A review's `sandbox` job sends the host a *plan*: the commits to build and the test runs that the model asked for. The plan never contains shell commands; the host works out the commands itself. Each plan arrives with a short-lived GitHub Actions OIDC token. The token's audience contains the SHA-256 hash of the plan, which ties the token to that plan and nothing else. The host runs one plan at a time.

## Setting up a host from scratch

Run these steps as root, from a checkout of the bot's repository.

1. Install Docker 26 or newer. Do not use the snap package.
2. Install gVisor: `sandbox/host/setup.sh runsc`. On bare metal with `/dev/kvm`, also run `sandbox/host/setup.sh kvm`.
3. Build the two container images: `sandbox/nix/build.sh --out sandbox/images.json`.
4. Install the service from the bot's flake: run `nix build`, then `nix profile install .` into root's profile, which is where the systemd unit looks for it.
5. Run `sandbox/host/setup.sh helper`, then `slice`, `network` and `units`. If reviews will use LocalNet, also run `sandbox/host/setup.sh localnet`.
6. Run `sandbox/host/setup.sh service`. This creates `/etc/dfreview/host.env` from the example file, generates the signing key at `/etc/dfreview/host-key`, installs the systemd unit, and prints the key's public entry. It does not start the service.
7. In `/etc/dfreview/host.env`, set `DFREVIEW_HOST_AUDIENCE` to the value of the variable with the same name in the Fund's repository. The value in the example file is a placeholder.
8. Publish the key. Open a pull request against the bot's repository that adds the printed entry (`id` and `publicKey`) to the `keys` list in `config/test-host.json`. Reviews ignore this host's results until the Fund's workflows use a commit that lists the key.
9. Start the service: `systemctl enable --now dfreview-host.service`.
10. Put a TLS reverse proxy in front of the service. The service listens on the loopback port named in its settings. The proxy must forward `/v1/plans`, `/v1/plans/<id>` and `/v1/plans/<id>/logs/<name>`.
11. Run `sandbox/host/setup.sh check`. It inspects the whole host and reports anything that is missing.

`sandbox/host/cleanup.sh` removes anything that a test session left behind.

## Replacing the signing key

The key is generated once and is never repaired in place. The service refuses to start if the key file is readable by the group or by others, because the key may already have been copied. To replace a key, generate a new file with `dfreview-host keygen <file>`, publish its public entry as in step 8, and point `DFREVIEW_HOST_KEY_FILE` at the new file.

## Contents of `sandbox/`

| Path | Contents |
|---|---|
| `host/` | Scripts and settings for the host machine: `setup.sh`, `cleanup.sh`, `reap.sh`, the disk-quota helper `dfr-sbx-ws`, the systemd units, and `dfreview-host.env.example`, which lists every variable the service reads. |
| `egress/` | The network that containers use to download dependencies: its firewall rules, the proxy configuration, and the list of package sources that downloads are allowed to reach. |
| `localnet/` | The pinned versions of the Splice LocalNet, their container images, and the scripts that download, test and provision them. |
| `nix/` | The Nix flake that builds the two container images, and `build.sh`, which loads them into the host's Docker. |
| `images.json` | The IDs of the images from the most recent build. Test runs use these. |

**This setup has not yet been run on a real host.** See `TODO.md` in the repository root.
