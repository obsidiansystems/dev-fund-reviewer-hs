# Installing the bot in canton-dev-fund

This is the Foundation's installation guide. It describes what must be added to the Fund's repository, how to create the GitHub App, which environments and variables are needed, how the test host fits in, and how the bot is updated.

**Nothing described here has been set up yet.**

## Overview

The bot runs as two GitHub Actions workflows in `canton-foundation/canton-dev-fund`:

- `dfreview-events.yml` receives every comment and issue event, runs the daily pass, acknowledges `/wrong` marks, and writes the status line for a delivery report by an account not linked to the grant.
- `dfreview-review.yml` performs one review each time it runs.

Both workflows build the bot with Nix at a pinned commit (`REVIEWER_SHA`) and then run it. The Foundation's GitHub App is the only identity that writes to the repository.

## Steps

1. Publish the bot's repository and protect its `main` branch: every change must go through a reviewed pull request and must pass the `build` job of the CI workflow. Switch on private vulnerability reporting in the repository's security settings, since `SECURITY.md` sends reporters there.
2. In the Fund's repository, create the three environments described below. Restrict each one to the `main` branch.
3. Create the GitHub App from `fund/app-manifest.json`. Store its private key and client ID in the `dfreview-write` environment. Install the App on `canton-dev-fund` only.
4. Set the repository variables described below. Set `DFREVIEW_AGENT` and `DFREVIEW_SANDBOX` to `off` until the model key and the test host are ready.
5. Add the lists of people under `.github/dev-fund-reviewer/`.
6. Add both workflow files in a single pull request, with `REVIEWER_SHA` set to a commit of the bot's repository.
7. When the model key and the test host are ready, delete `DFREVIEW_AGENT` and `DFREVIEW_SANDBOX`. The daily pass does not repeat a review posted before that while its report is unchanged, so have a listed reviewer start it again with `/verify`.
8. Before the first review that counts, start `dfreview-review.yml` by hand in `measure` mode on a past milestone. This runs every job but posts nothing.

## Files the Fund adds to its repository

| Path | Description |
|---|---|
| `.github/workflows/dfreview-events.yml` | A copy of `fund/workflows/dfreview-events.yml` from the bot's repository, with `REVIEWER_SHA` set. |
| `.github/workflows/dfreview-review.yml` | A copy of `fund/workflows/dfreview-review.yml`, with `REVIEWER_SHA` set. |
| `.github/dev-fund-reviewer/reviewers.yml` | The listed reviewers. Start from `fund/reviewers.example.yml`. This file can include the Fund's `sig-directory.md`. |
| `.github/dev-fund-reviewer/tagging.yml` | The people the bot is allowed to tag. Start from `fund/tagging.example.yml`. Without this file, the bot tags only the champion. |
| `.github/dev-fund-reviewer/grantees.yml` | Optional. Lists grantee accounts that the bot cannot work out for itself. Start from `fund/grantees.example.yml`. |

The bot reads these lists from the default branch only, so a pull request cannot change them for its own runs. The lists determine who may start a run, whose runs count against the daily limit, and who may be tagged. For that reason, every change to the lists and to the two workflow files should require review by an administrator (use CODEOWNERS).

## Environments

| Environment | Jobs that use it | Secrets | Variables |
|---|---|---|---|
| `dfreview-write` | `start-write`, `publish`, `ack` | `DFREVIEW_APP_PRIVATE_KEY` | `DFREVIEW_APP_CLIENT_ID` |
| `dfreview-model` | `evidence`, `investigate`, `assess` | `ANTHROPIC_API_KEY` | None |
| `dfreview-sandbox` | `sandbox` | None | `DFREVIEW_HOST_URL`, `DFREVIEW_HOST_AUDIENCE` |

No job uses more than one environment. As a result, no job has both access to the model and a credential that can write to GitHub.

The jobs in `dfreview-write` run only the writer program, `dfreview-write`. The writer calls no model. It posts the contents of `start.json` and `final.json` after checking them again. In `ack` it adds a reaction, or writes the status line for a delivery report by an account not linked to the grant.

**A difference from the prototype:** the prototype reached the model through workload identity federation and stored no key. This version reads an API key from the `dfreview-model` environment. Switching back to federation would require changes only to the steps of the model jobs and to `Dfreview.Agent.Loop`.

## Repository variables

| Variable | Meaning |
|---|---|
| `DFREVIEW_APP_SLUG` | The App's slug. The bot's login is the slug followed by `[bot]`. |
| `DFREVIEW_LABEL` | The name of the label that starts a review. |
| `DFREVIEW_AGENT` | Set to `off` to run every review without the model. The comment then contains the gates and the code checks, and says that the AI review did not run. |
| `DFREVIEW_SANDBOX` | Set to `off` to skip the test host. The review then uses no build or test results, and says so. |
| `DFREVIEW_SCAN_URL` | The public address of a Scan service that the jobs can reach. It is used to look up update IDs. Without it, on-chain checks are reported as not verified. |

## The GitHub App

The App's settings are in `fund/app-manifest.json`. It requests two permissions and nothing else:

- `issues: write`, to post the bot's comment and the "cc" comment and to add reactions;
- `organization_projects: write`, to set the Status on the project board.

The App subscribes to no events and is installed only on `canton-dev-fund`.

Note that the Projects permission covers every board in the organization. Only the bot's own code (`Dfreview.Board`, configured by `config/board.json`) restricts it to one field of one board.

## The test host

The test host is a single Linux machine with Docker and gVisor, hosted by Obsidian. `sandbox/README.md` explains how to set it up.

The host runs `dfreview-host`. This service holds an Ed25519 signing key. It holds no GitHub credential and has no access to the model. When it starts, it prints its public key and the key's ID. Obsidian adds these to `config/test-host.json` in the bot's repository by pull request. Until a key is listed there, reviews on GitHub use no build or test results.

`DFREVIEW_HOST_URL` is the host's HTTPS address. `DFREVIEW_HOST_AUDIENCE` is the prefix of the audience that the host requires in identity tokens. It must match the value in the host's own settings.

## Updating the bot

To update the bot, the Fund changes `REVIEWER_SHA` in both workflow files by pull request, after reading the diff between the old commit and the new one. The new commit must be on the bot's protected `main` branch, and the same pull request copies both workflow files from it again. The test host is then installed at the new commit (`sandbox/README.md`, step 2) and its service restarted. Until then it refuses every plan, and reviews use no build or test results.

A change to the bot's instructions (`prompts/`, `knowledge/`, `criteria/`) or to its model can be merged into the bot's `main` branch only if it comes with a score from the held-out evaluation that is within the allowed tolerance. The CI workflow of the bot's repository enforces this. See `eval/METHOD.md`.

Each job builds what it runs with `nix build` at the pinned commit. The three jobs that hold the App's key build only the writer (`#writer`), a package of its own of 21 modules; the other jobs build the whole bot. If a binary cache contains a build, the job starts quickly. Without a cache, every job compiles first, which takes several minutes for the whole bot.

With everything it needs at run time, a build of the whole bot takes about 110 MiB and one of the writer about 80 MiB.

## Reading the marks

A reviewer can mark a line of the bot's report as wrong by commenting `/wrong <id> [reason]` on the issue.

`dfreview marks <issue>` counts the marks on an issue's report. For each kind of line, it prints how many lines were posted and how many were marked wrong. Only marks by listed reviewers who belong to neither team and are not grantees are counted. Milestone 3 of the grant counts a report only if fewer than 20% of its verdicts and findings were marked wrong.

Under the counts it lists every mark: its link, who made it and who they are on the issue, and the line it names. `dfreview marks <issue> --jsonl` prints the marks that name a line of the report as JSON lines instead, in the prototype's `marks.jsonl` format (`docs/calibration.md`).

## Counting a month

A month with more reviews, builds or model spend than the limits under `month` in `config/limits.json` triggers a re-scope with the committee (`docs/design.md`, section 7). At the start of each month, someone from either team downloads the run manifests of the month before and adds them up. For November 2026:

```bash
gh run list -R canton-foundation/canton-dev-fund -w dfreview-review.yml -b main -e workflow_dispatch --created '>=2026-11-01' -L 1000 --json databaseId --jq '.[].databaseId' |
  xargs -I{} gh run download {} -R canton-foundation/canton-dev-fund -n dfreview-manifest -D manifests/{}
dfreview costs manifests --month 2026-11
```

The options `-b main -e workflow_dispatch` take only the runs dispatched on `main`, since the run of a pull request could upload any manifest. A run that its start refused has no manifest, and `gh` reports an error for it. It reports the same for a review whose `manifest` job failed, and the totals lack that review. GitHub deletes a manifest after 90 days, so keep the `manifests` folder.

`dfreview costs` prints the month's reviews, builds and model spend, each beside its limit, and then the same three by how the reviews ended. Measurement runs have a line of their own and are in no total. A manifest that cannot be read is named with the reason, and the totals lack it. Without `--month`, every month is printed.

A change in the model provider's price or terms triggers a re-scope too. On the same day, compare the provider's pricing page with `config/prices.json`, which names the page and the day it was last read.
