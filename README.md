# Dev Fund Reviewer

Dev Fund Reviewer is a bot that reviews milestone deliveries for the Canton Development Fund on GitHub. A team that has finished a milestone posts a delivery report as a comment on the milestone's issue. The bot then does the following:

1. It runs the committee's gates: has the milestone's champion endorsed the delivery, is a vote open, and are there unmerged dependencies?
2. It runs code checks on the report: do the links open, do the named files exist, is there a license, did CI pass, were the package versions published, and do the settings in the README match the code?
3. It checks that the evidence is complete. If it is not, the bot posts a list of what is missing and stops.
4. It asks a model to give each acceptance criterion a verdict (Met, Partly met, Not met or Can't verify). Where a criterion needs a human quality judgement, the model gives a "heads-up" instead of a verdict. The model must cite a location for every fact it relies on, and code opens each location to confirm it.
5. It builds and tests the delivered code on a test host, in containers isolated with gVisor.
6. In a separate job that has no access to the model, it opens every cited location a second time and drops any fact it cannot confirm.
7. It posts one advisory comment on the issue and updates the milestone's Status on the project board.

The bot never approves, votes or pays. Its scope is defined by the approved grant proposal (RFP-9); a copy is in `test/fixtures/proposal-table-style.md`.

This repository is a Haskell rewrite of FTP's TypeScript prototype. `docs/design.md` explains what was kept, what was dropped and why, and how the code is organised. `docs/comparison.md` compares the two versions feature by feature.

> **Read `TODO.md` before relying on anything here.** It lists what has not yet been run or reviewed.

## Status

This is the bot for Milestone 1 of the grant. The code builds, the tests pass, and reviews have been run from start to finish on a single machine, with the model switched off and on. Both workflows have also run in a test repository, again with the model off and on. There the bot posted its comment, told the champion of a heads-up and set the Status on a test board. In other runs there a test host built and tested the delivered code. On Obsidian's test host the bot has built and tested projects in every language it supports but Haskell, the code of one past milestone in a dry run with the model, and what reviews in that test repository sent it, with the model off and on (`sandbox/README.md`). Nothing has been run in the Fund's repository.

## Building

This needs Nix with flakes on x86-64 Linux. The flake builds for no other system.

```bash
nix develop            # provides GHC, cabal and the libraries
cabal build all
cabal test
```

Alternatively, `nix build` builds all three programs and runs the tests. The programs are placed in `result/bin`, each wrapped so that it can find the configuration and instruction folders. `nix build .#writer` builds `dfreview-write` alone: it is a package of its own, in `writer/`, so that the jobs that hold the App's token build nothing else.

| Program | Purpose |
|---|---|
| `dfreview` | Runs every job of a review on GitHub except the one on the test host and the ones that write to GitHub. It can also run a whole review on one machine, and it contains the evaluation tools. It never holds a write credential. |
| `dfreview-write` | The writer. This is the only program that runs with the GitHub App's token. It posts what the other jobs prepared, after checking it again. |
| `dfreview-host` | The service that runs on the test host. It accepts a plan authenticated by a GitHub OIDC token, runs the builds and tests, and signs the result. The same program has the commands that set up, check and clean the host, and one that starts a LocalNet for a person to enter (`dfreview-host --help`). |

## Running a review on one machine

```bash
export GITHUB_TOKEN=...        # a token with read access to public repositories
export DFREVIEW_ROOT=$PWD      # the folder that contains config/, criteria/, prompts/ and knowledge/
export DFREVIEW_AGENT=off      # or set ANTHROPIC_API_KEY instead, to run the model passes
cabal run dfreview -- review 554 --dry-run
```

This runs every job on issue 554 of `canton-foundation/canton-dev-fund` and writes nothing to GitHub. The output goes to `out/review-554-<run id>/`, which contains the JSON files of the jobs and `final.md`, the comment the bot would post. When that comment is cut to fit, the folder also contains `full.md`, the comment whole.

Without a token, GitHub allows only 60 API requests per hour, and a single review uses all of them.

Adding `--sandbox` also builds and tests the delivered code on your machine. This runs third-party code, so it needs a host that has been set up as described in `sandbox/README.md`.

Before you run the bot on a past milestone, add that milestone to `eval/exclusions.json`. A milestone that the bot has been run on, or whose review comments someone on the team has read, must never be selected for the held-out evaluation set. `eval/METHOD.md` explains why.

## Repository layout

| Path | Contents |
|---|---|
| `src/Dfreview/` | The library. Section 4 of `docs/design.md` describes its modules. |
| `app/` | The `Main` modules of `dfreview` and `dfreview-host`. |
| `writer/` | The package of `dfreview-write`: its `Main` and the modules it imports. |
| `test/` | One spec for each tested module. |
| `config/` | The gate list (`gates.yml`), limits, model prices, the board settings, the list of known third parties, and the test host's public keys. |
| `criteria/` | The rules for the code checks and the evidence checklist. |
| `prompts/`, `knowledge/` | The instructions for the model passes, and the Canton knowledge pack that is given to the passes that judge the criteria. |
| `eval/` | The held-out evaluation: its method, the list of past milestones, the exclusion ledger and the baseline. |
| `sandbox/` | The files the test host needs: systemd units, the egress proxy's configuration, the flake for the image that builds run in, and the pinned LocalNet versions. `sandbox/README.md` explains how a run is isolated and how to set up a host with `dfreview-host`. |
| `fund/` | What the Fund needs to install the bot: the two workflows and drafts of the lists of people, which it adds to its own repository, and the settings of the GitHub App. |
| `docs/` | `design.md`, `requirements-collection.md`, `steps.md`, `threat-model.md`, `deploy.md`, `calibration.md`, `calibration-result.md`, the Milestone 1 requirements and committee questions, `comparison.md`, `parity-plan.md` and `extraneous.md` on the prototype, and `review-notes.md` for a second reviewer. |

## How a review is structured

A review is a sequence of jobs that share one folder, called the run folder. Each job is a single command. It reads the files written by earlier jobs and writes files of its own. Before a job reads a file, it checks the file's SHA-256 digest against the digest that the writing job published, so that no job can tamper with another job's output unnoticed.

| Job | Command | Output | Uses the model? |
|---|---|---|---|
| route | `dfreview route` | Decides which reviews an event starts | No |
| start | `dfreview start <issue> --dir D` | `start.json` | No |
| | `dfreview-write start --dir D` | Posts a status line on GitHub, and writes `board.json` | No |
| checks | `dfreview collect --dir D` | `checks.json` | No |
| evidence | `dfreview evidence --dir D` | `evidence.json` | One pass |
| investigate | `dfreview investigate --dir D` | `investigate.json`, `queued.json` | One pass |
| sandbox | Runs on the test host | `sandbox.json` (signed) | No |
| assess | `dfreview assess --dir D` | `assess.json` | Two passes |
| verify | `dfreview verify --dir D` | `final.json`, `final.md`, `verdicts.json`, and `full.md` when the comment is cut | No |
| | `dfreview-write publish --dir D` | Posts the comment and sets the board Status on GitHub | No |
| manifest | `dfreview manifest --dir D` | `manifest.json` | No |

`src/Dfreview/Job/Review.hs` runs the same sequence in a single process. It is the best place to start reading the code.

## License

Apache-2.0.
