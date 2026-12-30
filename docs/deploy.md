# Installing the bot in canton-dev-fund

This is the Foundation's installation guide. It describes what must be added to the Fund's repository, how to create the GitHub App, which environments and variables are needed, how the test host fits in, what starts a review, and how the bot is updated and switched off.

**Of what is described here, only the test host is set up, so far for a test repository.**

## Overview

The bot runs as two GitHub Actions workflows in `canton-foundation/canton-dev-fund`:

- `dfreview-events.yml` receives each new or edited comment and each issue that is opened, edited or given a label, runs the daily pass, acknowledges `/wrong` marks, and writes the status line for a delivery report by an account not linked to the grant.
- `dfreview-review.yml` performs one review each time it runs.

Both workflows build the bot with Nix at a pinned commit (`REVIEWER_SHA`) and then run it. The Foundation's GitHub App is the only identity that writes to the repository.

## Steps

1. Obsidian moves the bot's repository to `canton-foundation/dev-fund-reviewer`, with an account that may create repositories there. Name its default branch `main` and make it public, so that the workflows can build the bot from there (`REVIEWER_REPOSITORY`). Give both teams access to it again, since they maintain it. Protect `main`: every change must go through a reviewed pull request and must pass the `build` job of the CI workflow. Switch on private vulnerability reporting in the repository's security settings, since `SECURITY.md` sends reporters there.
2. In the Fund's repository, create the three environments described below. Restrict each one to the `main` branch.
3. Create and install the GitHub App as described below.
4. In the Fund's repository, create the label that starts a review, under a name of your choice. Set the repository variables described below. Set `DFREVIEW_AGENT` and `DFREVIEW_SANDBOX` to `off` until the model key and the test host are ready.
5. Add the lists of people under `.github/dev-fund-reviewer/`.
6. Add both workflow files in a single pull request, copied from the latest commit on the bot's `main`. Set `REVIEWER_SHA` in both to the full SHA of that commit. The organization must allow the actions that they use, which are GitHub's own and `cachix/install-nix-action`. Then disable `dfreview-events.yml` in the Actions tab, since from the merge on it starts reviews, which post comments.
7. The teams pay for the model and give you its key, which belongs to a workspace with a spending limit. The workspace keeps the provider's standard retention of 30 days, since Claude Opus 5.6 refuses a request from one without it. Store the key in the `dfreview-model` environment. Then delete `DFREVIEW_AGENT`. When the test host is ready, set the two variables of `dfreview-sandbox` ("The test host" below) and delete `DFREVIEW_SANDBOX`. The daily pass does not repeat a review posted before that while its report is unchanged, so have a listed reviewer start it again with `/verify`.
8. Make the first run described below. When it is good, enable `dfreview-events.yml` again. If it was off for more than a day, start the reviews of the reports posted or changed meanwhile with `/verify`, since the daily pass looks back 48 hours only.

## Files the Fund adds to its repository

| Path | Description |
|---|---|
| `.github/workflows/dfreview-events.yml` | A copy of `fund/workflows/dfreview-events.yml` from the bot's repository, with `REVIEWER_SHA` set. |
| `.github/workflows/dfreview-review.yml` | A copy of `fund/workflows/dfreview-review.yml`, with `REVIEWER_SHA` set. |
| `.github/dev-fund-reviewer/reviewers.yml` | The listed reviewers. Start from `fund/reviewers.example.yml`. This file can include the Fund's `sig-directory.md`. |
| `.github/dev-fund-reviewer/tagging.yml` | The people the bot is allowed to tag. Start from `fund/tagging.example.yml`. Without this file, the bot tags only the champion. |
| `.github/dev-fund-reviewer/grantees.yml` | Optional. Lists grantee accounts that the bot cannot work out for itself. Start from `fund/grantees.example.yml`. |

The bot reads these lists from the default branch only, so a pull request cannot change them for its own runs. The lists determine who may start a run, whose runs count against the daily limit, and who may be tagged. For that reason, every change to the lists and to the two workflow files should require review by an administrator. Add these lines at the end of the Fund's `CODEOWNERS`, and require review from code owners in the protection of `main`:

```
/.github/dev-fund-reviewer/ @canton-foundation/admins
/.github/workflows/dfreview-events.yml @canton-foundation/admins
/.github/workflows/dfreview-review.yml @canton-foundation/admins
```

A list that the bot cannot read stops it, such as one that is not valid YAML, or a `reviewers.yml` that writes a login with its `@` or includes a `sig-directory.md` that has moved. The runs of both workflows then fail in their first job, the log of that job names the mistake, and nothing is posted. So look at the next run in the Actions tab after each change.

## Environments

| Environment | Jobs that use it | Secrets | Variables |
|---|---|---|---|
| `dfreview-write` | `start-write`, `publish`, `ack` | `DFREVIEW_APP_PRIVATE_KEY` | `DFREVIEW_APP_CLIENT_ID` |
| `dfreview-model` | `evidence`, `investigate`, `assess` | `ANTHROPIC_API_KEY` | None |
| `dfreview-sandbox` | `sandbox` | None | `DFREVIEW_HOST_URL`, `DFREVIEW_HOST_AUDIENCE` |

No job uses more than one environment. As a result, no job has both access to the model and a credential that can write to GitHub.

The jobs in `dfreview-write` run only the writer program, `dfreview-write`. The writer calls no model. It posts the contents of `start.json` and `final.json` after checking them again. In `start-write` it also reads the project board for the gates. In `ack` it adds a reaction, or writes the status line for a delivery report by an account not linked to the grant.

**A difference from the prototype:** the prototype reached the model through workload identity federation and stored no key. This version reads an API key from the `dfreview-model` environment. Switching back to federation would require changes only to the steps of the model jobs and to `Dfreview.Agent.Model`.

## Repository variables

| Variable | Meaning |
|---|---|
| `DFREVIEW_APP_SLUG` | The App's slug. The bot's login is the slug followed by `[bot]`. |
| `DFREVIEW_LABEL` | The name of the label that starts a review. While it is not set, no label does. |
| `DFREVIEW_AGENT` | Set to `off` to run every review without the model. The comment then contains the gates and the code checks, and says that the AI review did not run. |
| `DFREVIEW_SANDBOX` | Set to `off` to skip the test host. The review then uses no build or test results, and says so. |
| `DFREVIEW_SCAN_URL` | The public address of a Scan service that the jobs can reach, which ends with `/api/scan`. The update IDs that a delivery report cites are looked up there. One that this Scan does not have, such as an ID of another network, is reported as not verified. So are all of them when no address is set, or when it does not answer as a Scan does. Question 31 of the [questions for the committee](committee-questions-m1.md) asks for one of MainNet. |

## The GitHub App

`fund/app-manifest.json` lists the App's settings. An owner of the `canton-foundation` organization creates the App by hand, in the organization's settings under Developer settings, GitHub Apps, New GitHub App:

| Setting | Value |
|---|---|
| GitHub App name | `dev-fund-reviewer` |
| Description | The `description` in that file |
| Homepage URL | `https://github.com/canton-foundation/dev-fund-reviewer` |
| Webhook | Not active |
| Repository permissions | Issues, read and write: to post the bot's comment and the "cc" comment and to add reactions. GitHub adds Metadata, read-only |
| Organization permissions | Projects, read and write: to read the project board for the gates and to set the Status on it |
| Events | None |
| Where it can be installed | Only on this account |

The App gets no other permission. On the App's settings page:

1. Copy the client ID to the variable `DFREVIEW_APP_CLIENT_ID` of the `dfreview-write` environment.
2. Generate a private key. Store the text of the file as the secret `DFREVIEW_APP_PRIVATE_KEY` of the same environment, and delete the file.
3. Install the App on the repository `canton-dev-fund` only.

The App's slug, for `DFREVIEW_APP_SLUG`, is the last part of the address of that page.

Note that the Projects permission covers every board in the organization. Only the bot's own code (`Dfreview.Board`, configured by `config/board.json`) restricts it to one field of one board.

## The test host

The test host is a single Linux machine with Docker and gVisor, hosted by Obsidian. `sandbox/README.md` explains how to set it up.

The host runs `dfreview-host`. This service holds an Ed25519 signing key. It holds no GitHub credential and has no access to the model. When it starts, it prints its public key and the key's ID. `config/test-host.json` in the bot's repository lists both, and a review on GitHub uses only results that a key listed there signed. A TLS proxy in front of it forwards the paths that the jobs on GitHub use (`sandbox/README.md`, step 13).

The host tests one review at a time, and a review waits for its result until 95 minutes after its start. Several reviews started at once can therefore end with no builds or tests. Each then says so, and a `/verify` starts it again.

`DFREVIEW_HOST_URL` is the host's HTTPS address, which Obsidian gives you. `DFREVIEW_HOST_AUDIENCE` is the prefix of the audience that the host requires in identity tokens. Set it to the same address and tell Obsidian, since the host's own settings must hold the same value (`sandbox/README.md`, step 10). Tell them the commit in `REVIEWER_SHA` too. The host must be installed at that commit (step 2 there), or it refuses every plan, and reviews use no build or test results.

## The first run

Take a past milestone that `eval/exclusions.json` lists, such as issue 554, since any other may still be drawn for the held-out evaluation. In the Actions tab of the Fund's repository choose "Dev Fund Reviewer (review)", then "Run workflow", and fill in two fields:

- "The milestone issue's number" (`issue`): `554`
- "review, or measure" (`mode`): `measure`

A good run skips `start-write` and `publish`, as a measurement posts nothing, and `sandbox` while `DFREVIEW_SANDBOX` is `off`. Every other job succeeds. The comment it would post is `final.md` in the artifact `dfreview-final` on the run's page. It has a line for each gate, and a verdict or a heads-up for each criterion. While `DFREVIEW_AGENT` is `off`, it says that the AI review did not run, and each criterion has "No verdict".

This run does not use the App. The first review does, in the job `start-write`.

## What starts a review

A review starts when the grantee posts a delivery report on an open milestone issue. It also starts when the grantee, the milestone's champion or a listed reviewer edits the report, comments `/verify` or adds the label. After a new or edited report it first waits ten minutes, so that the corrections a team makes right after posting are part of the same review and do not use up another of its daily runs. Adding a label takes the triage role in the repository. On a closed issue the grantee cannot start a review, and one that somebody else starts there tags nobody and leaves the board as it is. Anyone with write access to the repository can start one by hand too, in the Actions tab as in the first run, with `mode` left at `review`. A delivery report is one of these:

- a comment with more than 300 characters besides quoted lines and pictures, a word about the delivery, such as "delivered" or "released", and a link or a picture;
- the issue's own text, when it says that something was delivered and has at least two links. The comments are then not read as the report.

Any other comment with a link or a picture starts no review by itself. On an issue where nobody posted a report, a listed reviewer, the champion or, by hand, anyone with write access can still start one. It reads the grantee's comments with a link or a picture in place of the report, and holds the work to the day of the last of them. When the grantee posted no such comment, the review reads none. It then says how many comments the grantee posted without a link or a picture, and names the accounts not linked to the grant that posted one with either, the last five at most. A listed reviewer or the champion can then link the one that delivered with `/verify @login`, which starts the review again. When a listed reviewer or the champion is the one who delivered, name the account in `grantees.yml` first, since the command links neither. That file counts only on an issue that names the grant's merged proposal.

An issue counts as a milestone's when it has the label `milestone-tracking` or its title names a milestone, unless it has the label `proposal-tracking` or is marked as a scope amendment or an uplift vote. Nobody can start a review on an amendment or an uplift vote. The monthly reports of the maintenance grants have neither the label `milestone-tracking` nor a milestone in the title. On such an issue only a listed reviewer or the champion can start a review. The bot reads who the champion is from the grant's merged proposal, which the issue names, unless that pull request holds several proposals.

At 05:23 UTC every day, the daily pass looks at the open milestone issues that changed in the last 48 hours. It starts a review of each report that is new or changed since its last review, at most 50. It fails and starts none when 500 or more open issues and pull requests changed in that time. No more than 30 reviews run on one day (`reviewsPerDay` in `config/limits.json`), and the grantee starts at most three of them on one issue, edits of the report included (`runsPerDay`). The next daily pass looks again at the reports left over. A `/verify` over the limit has to be repeated the next day.

## Updating the bot

To update the bot, the Fund changes `REVIEWER_SHA` in both workflow files by pull request, after reading the diff between the old commit and the new one. The new commit must be on the bot's protected `main` branch, and the same pull request copies both workflow files from it again. Tell Obsidian the new commit, so that they install the test host at it (`sandbox/README.md`, step 2) and restart its service. Until then it refuses every plan, and reviews use no build or test results.

The bot's settings belong to the pinned commit too, the committee's gate list (`config/gates.yml`) among them. A change to one that is merged in the bot's repository counts in the Fund's reviews only after such an update.

A change to the bot's instructions (`prompts/`, `knowledge/`, `criteria/`), to the code of its model passes (`src/Dfreview/Agent/`), or to its model and most of its other settings (`config/`) needs a score from the held-out evaluation that is within the allowed tolerance (`eval/METHOD.md`, section 8). The bot's CI holds back a change without one once `eval/baseline.json` holds the score of the first graded run. Until then it passes every such change, so read these folders in the diff.

Each job builds what it runs with `nix build` at the pinned commit. The three jobs that hold the App's key build only the writer (`#writer`), a package of its own of 21 modules; the other jobs that run the bot's code build the whole bot. No binary cache is set up, so each of these jobs compiles first. The jobs `dispatch` and `sandbox` build nothing. On GitHub's runner the whole bot with its tests took seven minutes to build and the writer two and a half. In a test repository a review with the model off took 40 minutes from its first job to its comment, with the tests of each build left out.

With everything it needs at run time, a build of the whole bot takes about 110 MiB and one of the writer about 80 MiB.

## Switching off, going back and replacing a key

- **Off:** in the Actions tab, disable both workflows and cancel the runs that are still going. The job `publish` of a cancelled review runs all the same. It posts the review if that is finished, and otherwise writes on the issue that the run could not finish. To stop every write at once, an owner of the organization first suspends the App's installation. After more than a day off, start the reviews of the reports posted or changed meanwhile with `/verify`. The next daily pass can be a day away, and it looks back 48 hours only.
- **Back:** revert the pull request of the last update, and tell Obsidian the commit that `REVIEWER_SHA` then names, so that they install the test host at it.
- **The App's key:** generate a new private key on the App's settings page, replace the secret `DFREVIEW_APP_PRIVATE_KEY`, and delete the old key on that page.
- **The model key:** ask the teams for a new one and replace the secret `ANTHROPIC_API_KEY`. The teams delete the old one.
- **The test host's key:** Obsidian replaces it (`sandbox/README.md`, "Replacing the signing key").

## Reading the marks

Anyone can mark a line of the bot's report as wrong by commenting `/wrong <id> [reason]` on the issue. FTP answers every mark there (`docs/calibration.md`).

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
