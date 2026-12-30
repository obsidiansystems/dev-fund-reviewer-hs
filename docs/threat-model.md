# Threat model

Milestone 1 of the proposal says: "The Security SIG has reviewed the workflow." This page is what the SIG reviews, together with the two workflow templates in `fund/workflows/` and this repository at the commit the Fund pins. It covers what the bot protects, who could attack it and what each job holds. For each attack path it gives the mitigation, where the mitigation lives in the code, and the risk that remains.

FTP wrote the threat model of the prototype. This one follows its structure and its numbering of attack paths (T1 to T30), checked against the Haskell code. Where this version does less than the prototype did, the path says so.

**Nothing here has run in the Fund's repository yet.** The GitHub App, its environments and the Fund's installation of the workflows are not set up. Obsidian's test host is, so far for a test repository. In a test repository both workflows have run with a GitHub App and a board made for the test, with the model off and on. A test host on a test machine, and then Obsidian's, has run builds and tests for it in the sandbox with the model off, and Obsidian's also with the model on. In one measurement run for it, three of the runs were on a LocalNet. On a test machine there have also been dry runs with the model and with a LocalNet. One of them called the model from the test machine and ran its builds and tests, also those on LocalNet, on Obsidian's test host (`sandbox/README.md`, "What ran on Obsidian's test host"). Where this page describes the rest, it describes what the code and templates do. `TODO.md` lists what is known to be missing.

## In short

- The Foundation's GitHub App is the only identity that writes comments, reactions and the board. Its key is a secret of the environment `dfreview-write`, which only three jobs use: `start-write`, `publish` and `ack`. They run only the writer program, `dfreview-write`, and have no model access (T9, T11).
- Model access is the secret `ANTHROPIC_API_KEY` of the environment `dfreview-model`, which only the `evidence`, `investigate` and `assess` jobs use (T10). The prototype used workload identity federation and stored no key.
- No job holds both model access and a write credential.
- Code from a delivery runs only on the test host, in gVisor containers that hold no keys. While fetching dependencies they reach only approved package sources through the session's proxy. While building, testing and running they have no network, or only three services of the review's own LocalNet (T21, T22, T24).
- The model has read-only tools, fifteen fixed templates for builds, tests and runs of the delivered code, and no secrets. Code checks every fact it cites, a second pass tries to break every verdict, and the `verify` job, which has no model access, opens every cited source again before anything is posted (T15).
- GitHub's Projects permission covers every board of the organisation. Only the bot's own code limits it to the Status field of the Dev Fund Milestones board (T11).

## What is protected

| What | Why it matters | Where it is |
|---|---|---|
| The App's private key | It mints tokens that can write to the Fund repository's issues and change any project board of the organisation | A secret of the environment `dfreview-write` in the Fund repository |
| App installation tokens | The key's powers, narrowed per job, for up to one hour | Minted in `start-write`, `publish` and `ack` |
| The model key | It spends the payer's model budget | A secret of the environment `dfreview-model` |
| The Fund repository and its other workflows | They run the Fund's process: the vote app, the tally workflow and its secret, the milestone tracker | `canton-foundation/canton-dev-fund` |
| The board | Staff keep the Status of every milestone there, and the App's permission reaches every board of the organisation | Project 5, "Dev Fund Milestones" |
| The integrity of a review | Reviewers and the committee read the gates, verdicts, heads-ups and Status; Milestone 3 counts listed reviewers' `/wrong` marks | The bot comment, the run's artifacts, the board |
| The test host | It runs code from every delivery | Obsidian's host |
| The model budget | USD 25 a review | `config/limits.json`, `config/prices.json` |

## What is trusted

- GitHub: each job runs on a fresh virtual machine, and environments, branch protection, OIDC tokens and the API work as documented.
- Anthropic: the API and its workspace limits work as documented. The provider sees everything the model reads, and all of it is public. It keeps the requests and the answers for 30 days.
- gVisor, Docker and the test host's kernel: they are the boundary around code from deliveries.
- The Foundation's admins, who review every change to the workflow files, the Fund-side lists and the pin of the bot's commit. People with write access can dispatch manual runs, which are not charged unless they are reviews that someone in the grantee set starts, and edit any comment.
- The maintainers of this repository. In the Fund's workflows their commits run only after the Fund pins them.
- Obsidian, which runs the test host and holds its signing key.
- nixpkgs and `cache.nixos.org`, from which the jobs build the bot (T28).
- npm, crates.io, PyPI, GitHub's release times and the configured Scan, as sources of facts.

## Who could attack, and how

| Attacker | Controls | Could try to |
|---|---|---|
| A grantee | The delivery report and when it is edited, the delivered code and tests, and the pages and packages the team publishes | get Met without delivering, hide instructions for the model, run up cost or use up the run limit, move the board, break out of the test container |
| A stranger | Any GitHub account: comments, issues, `/wrong` marks, pull requests to this repository, packages and pages a delivery uses | start paid runs, forge the bot's state, post a comment that the review reads in place of the grantee's report, steer a review through a linked page or a comment before the report |
| A compromised dependency or registry | Haskell packages and Nix inputs of the bot, pinned actions, the test environment's images, a team's dependencies while fetching | steal the App key or model access, change review data, attack the test host |
| Text hidden in a report or in code | What the model reads | make the model give a wrong verdict, skip an item, fetch a page, write a link or a tag |
| A compromised bot commit | All bot code once the Fund pins it, and the host service once its operator installs it | spend the model budget, post false reviews, misuse the board token, sign false results |
| A misbehaving model | The text and tool calls of every turn | invent facts, loop, overspend, refuse, write quality or vote words |
| A compromised test host | The runs, their logs and the results it signs | forge build and test results |

## Trust boundaries

### Jobs on GitHub

Both templates set `permissions: {}` at the top, so a job gets only what it lists. The bot uses no `pull_request` or `pull_request_target` events. `dfreview-events.yml` routes events, runs the daily pass, acknowledges marks and writes the status line for a report by an account not linked to the grant. `dfreview-review.yml` runs one review, and only one at a time per issue (concurrency group `dfreview-<issue>`).

Every job that runs bot code first checks that `REVIEWER_SHA` is a full commit SHA and not the template's zero placeholder, then builds the bot with `nix build github:<repository>/<sha>`. The build step names no secret.

| Job | Environment | `GITHUB_TOKEN` | App token | Model key | OIDC token | Runs bot code | Writes |
|---|---|---|---|---|---|---|---|
| `classify` | none | `contents: read`, `issues: read` | no | no | no | `dfreview route` | a decision as job outputs |
| `dispatch` | none | `actions: write` | no | no | no | no (`gh`, `jq`) | dispatches of `dfreview-review.yml` |
| `ack` | `dfreview-write` | none | `issues: write` | no | no | the writer only | one reaction, or the status line for a report by an account not linked to the grant |
| `start` | none | `contents: read`, `issues: read`, `actions: read` | no | no | no | `dfreview start` | `start.json` |
| `start-write` | `dfreview-write` | none | `issues: write`, then a token that can only read the board | no | no | the writer only | the status line and reaction from `start.json`, and `board.json` |
| `checks` | none | `contents: read`, `issues: read` | no | no | no | `dfreview collect` | `checks.json` |
| `evidence`, `investigate`, `assess` | `dfreview-model` | read scopes | no | yes | no | `dfreview evidence` etc. | their artifacts |
| `sandbox` | `dfreview-sandbox` | `id-token: write` | no | no | for the test host, bound to the plan | no (`curl`, `jq`) | `sandbox.json` and the session's logs |
| `verify` | none | read scopes | no | no | no | `dfreview verify` | `final.json`, `final.md`, `verdicts.json`, and `full.md` when the comment is cut |
| `publish` | `dfreview-write` | none | `issues: write`, then a board token | no | no | the writer only | the bot comment, at most one cc comment, a reaction, the Status |
| `manifest` | none | none | no | no | no | `dfreview manifest` | `manifest.json` |

Data moves between jobs as artifacts. Any job of a run can replace another job's artifact, so each producing job outputs its artifact's SHA-256, and every later job refuses an artifact whose digest differs (T8).

### The test host

From the outside in:

1. **The service,** `dfreview-host` (`Host.Server`). It takes a plan with a GitHub OIDC token. The token names the SHA-256 of the request's body, so the host first reads and parses the body, and refuses one larger than 8 MiB. Nothing of the plan is stored or run before the token passes (`Host.Routes`, `Host.Oidc`). The host returns a result signed with its Ed25519 key (`Sandbox.Signing`). It holds no GitHub or model credential. The key is read and checked when the service starts (`Host.Config.readHostConfig`), and the key file must not be readable by group or others.
2. **The orchestrator,** the same program, running as root. It calls `docker` with argument lists and never through a shell on the host (`Sandbox.Docker`, `Dfreview.Process`).
3. **The session's disk:** one file system of `diskGiB` per session (`Sandbox.Disk`). Each run has a folder on it, which is removed when the run ends (`Sandbox.Session.Run`).
4. **The session proxy:** Squid under gVisor, as user 65534, with a read-only root, on the egress network and the session's internal network (`Sandbox.Proxy`).
5. **Run containers:** gVisor, user 1000, no capabilities, `no-new-privileges`, a read-only root, a size-limited `/tmp`, and no keys. Phase 1 (fetch) reaches only the proxy; phase 2 (build and test), and the build of packages that some runs have before it, have no network (`Sandbox.Docker.containerArgs`).
6. **LocalNet:** Splice LocalNet under runc, on its own network, from a pinned compose tree (`Sandbox.Localnet`). A run that needs a node is on a second internal network, which only LocalNet's canton, splice and nginx containers join (`Sandbox.Localnet.Attach`). See T24.

## Attack paths

### GitHub, credentials and the board

**T1. A stranger starts paid runs, or takes the place of the grantee's report.**
- Mitigation: an event on an issue starts a run only for someone in the milestone's grantee set, the milestone's champion or a listed reviewer, and a run by hand takes write access to the repository. A report by anyone else starts nothing and, while the grantee set has no report on the issue and the bot comment shows no review running, gets a status line saying the account is not linked to the grant. `/verify` and the label start nothing when anyone else uses them. The lists are read from the Fund repository's default branch only. The author of the proposal PR and its commit authors become grantees only once the PR is merged.
- Where: `Trigger.decide`, `Trigger.Decision`; `Checks.Report.pickReport`; `Grantees.granteeSet`; `People.loadFundLists`; the status line: `Job.Route.unlinkedOf`, `ack` in `dfreview-events.yml`, `Write.Main.writeUnlinked`.
- Left: a listed reviewer or the milestone's champion can link any account that is neither a listed reviewer, the champion nor a grantee, and whose report on the issue the review would then read, or who posted a comment with a link or a picture there while the grantee set has no report (`/verify @login`); two accounts named in one command, each tested alone, can both be linked while the review reads the report of only one. While the grantee set has no report, a report by an account outside the grant keeps the review from reading the grantee's comments with a link or a picture, and the review names that account instead. When nobody posted a report, and the grantee set no comment with a link or a picture, the review names the last five accounts not linked to the grant that posted one and counts the rest, and apart from them, in the same way, the listed reviewers and champions: a passer-by can be among those named, and the team among those counted. Any account can put the line for its own report in place of the bot comment's status line once while that line stands. A report gets no line when the line would make the bot comment longer than GitHub takes, since the writer does not cut a posted review for it. The `ack` job is in no concurrency group: when a review's start writes after the job has read the bot comment and before it writes, the job puts back the comment as it read it, with its line. Until that review ends, the comment shows no review running, so another line can undo the review it posts, state included, and the route reads a state without the run and the accounts its `/verify` linked; the review's end writes them back from `start.json`, and if it never writes, they stay lost. The end of a run whose start could not write can be undone the same way. Two writers that find no bot comment at once, two lines or a line and a start, post two bot comments, of which only the oldest is read. A report posted while a review runs, after that review's `checks` job read the issue, gets no line and is named by no review until its author posts another report or edits it, or another review runs. An edited report, or one in the issue's body, also gets no line when a newer edit on the issue cancels the waiting `classify` job that would route it, since the daily pass asks for no line.

**T2. A grantee runs up cost or uses up a milestone's runs.**
- Mitigation: three charged runs per milestone issue per UTC day, report edits included, and thirty reviews per UTC day on all issues together (`config/limits.json`). The start of a review counts the reviews dispatched before it today from GitHub's list of the workflow's runs, and does not go on past the limit; when the list cannot be read, the limit is taken as reached. Each review has a 120-minute deadline and a USD 25 model cap. Only one review runs per issue at a time.
- Where: `Trigger.Decision.admit`; `Trigger.History`, `Job.Start.withinDailyLimits`; `State`; `Agent.Budget`, `Agent.Loop.runPass`.
- Left: every dispatched run counts against the daily limit, also one that its start then refused, so someone who can make the router dispatch runs can use the day's reviews up. The router dispatches only for the grantee set, the milestone's champion and listed reviewers. A measurement counts too, but is not held to the limit. No monthly limit stops a review (question 24).

**T3. The bot triggers itself or another workflow.**
- Mitigation: events from bot accounts start nothing and write nothing, in the `if:` of `classify` and again in `Trigger.decide`, and a text a bot wrote gets no status line, whoever edits it. The bot comment's first line is always the marker `<!-- dev-fund-reviewer -->`, so it never starts with a command another bot reads. The cc comment starts with "cc". The posting policy and the writer both check this.
- Where: `Trigger.decide`; `Job.Route.unlinkedOf`; `State.withState`; `Post.Policy.checkPublish`; `Write.Check.checkComment`, `checkCc`.

**T4. Someone forges or edits the bot's state.**
- Mitigation: the state is read only from the oldest comment by the App's login that starts with the marker, and only when its line parses and names the issue. When the state cannot be used, the start rebuilds the issue's run count from the run history; when that cannot be read either, no review starts.
- Where: `State.findBotComment`, `State.readState`; `Trigger.History.rebuiltState`, `Job.Start.withinDailyLimits`.
- Left: people with write access can edit the bot comment and keep the line valid, or delete the comment, for example to reset the run count. They can already start uncharged manual runs. A rebuilt state holds only the runs: a listed reviewer or the milestone's champion has to link accounts again, the daily pass can review an unchanged report once more, and the bot can tag the same people again.

**T5. Text from an event reaches a shell.**
- Mitigation: event text reaches scripts only through environment variables and the event file that GitHub writes, never through a `${{ }}` expression in a `run:` script. The review workflow checks every input's shape before using it (issue and comment ids are numbers, the cutoff is an ISO time, the starter is a GitHub login), and takes the trigger and starter from the inputs only when `github-actions[bot]` dispatched the run.
- Where: the start step of `dfreview-review.yml`; `dispatch` and `ack` in `dfreview-events.yml`.
- Left: nothing tests the templates mechanically; the SIG checks them.

**T6. A job that runs bot code misuses its runner.**
- Mitigation: the `GITHUB_TOKEN` of every job that runs bot code holds read scopes at most. The writing jobs' token holds none.
- Left: the jobs can write Actions cache entries; this matters only if a workflow of the Fund repository starts restoring a cache.

**T7. Dispatches of the wrong workflow, or with false inputs.**
- Mitigation: the job that holds `actions: write` runs no bot code and dispatches only `dfreview-review.yml`. A dispatch by anyone other than `github-actions[bot]` is treated as a manual run by whoever dispatched it. When the run starts, it decides again whether to run, on the issue as it is at that moment.
- Left: another workflow of the Fund repository that holds `actions: write` dispatches as `github-actions[bot]` too, and can name any starter and trigger.

**T8. An artifact is replaced between jobs.**
- Mitigation: each job writes its artifact with its SHA-256 as a job output, and every job that reads an artifact checks it against the digest it was given, `DFREVIEW_DIGEST_<NAME>`. In GitHub Actions a digest must be given.
- Where: `Artifact.writeArtifact`, `Artifact.readArtifact`; the `env` of every job in `dfreview-review.yml`.
- Left: the job that makes an artifact runs bot code on what the grantee wrote, and can still put wrong data in it (T28, T30).

**T9. The App key or an App token is stolen or misused.**
- Mitigation: the key is a secret of `dfreview-write`. Only `start-write`, `publish` and `ack` name that environment, and they run only `dfreview-write`, which calls no model and checks each artifact against its digest before writing from it. The writer is a package of its own (`writer/`): those three jobs build only it, which is 21 modules and 15 packages, and none of the code that reads a delivery report, a delivered repository, a linked page or a log. Of what others wrote it reads the issue's title and labels, the first line of the comment it acknowledges, and the issue's comments, to find the bot's own. The token is minted after the writer is built, by a pinned `actions/create-github-app-token`, with only `issues: write` (and, in `start-write` and `publish`, a second token for the board, which in `start-write` can only read it).
- Where: `Write.Main`, `Write.Check`, `Write.GitHub`; `writer/dev-fund-reviewer-writer.cabal`; the flake's `writer` output; the writing jobs in both templates.
- Left: the writer's own packages and nixpkgs (T28) and the pinned commit (T30) are trusted as much as the writer itself. The prototype ran its writer from a sparse checkout of five files with no packages installed. The `issues: write` permission also allows editing and deleting comments, changing labels and closing issues.

**T10. The model key is stolen or misused.**
- Mitigation: the key is a secret of `dfreview-model`, which only the three model jobs name, each in the one step that runs the model. Setting `DFREVIEW_AGENT=off` runs them without the model.
- Where: `Agent.Model.modelFromEnv`; the model jobs of `dfreview-review.yml`.
- Left: a stored key lasts until it is rotated, and code in a model job (a compromised dependency or commit) can read it and spend up to the workspace's limits. The prototype avoided a stored key with workload identity federation.

**T11. The board is misused through the organisation-wide token.**
- Mitigation: one constant mutation, `updateProjectV2ItemFieldValue`, whose ids come only from two reads. The board, field and option names in `config/board.json` are resolved on every run, and nothing is written if one of them does not resolve. The bot writes only on an open milestone issue that is already on the board and not archived. It changes the Status only when it is empty, In Progress, Ready for evidence or Ready for Milestone Review, and it sets only the last two. If a person made the latest change and the report has not changed since, the bot leaves the Status alone. It reads the Status back after writing.
- Where: `Board.decideStatus`; `Board.GitHub.readBoard`, `setStatus`; `config/board.json`.
- Left: whoever holds the key or the board token of `publish` can change any board of the organisation, and whoever holds that of `start-write` can read them all; only code keeps the bot to one field.

**T12. A job's OIDC token is used with another service.**
- Mitigation: only the sandbox job holds `id-token: write`. The host checks the token's issuer, audience (which carries the plan's SHA-256), repository and owner ids.
- Where: `Host.Oidc`; the sandbox job.
- Left: a service elsewhere that trusts the Fund repository's tokens with a wide rule would accept the sandbox job's token.

### The review's content

**T13. Hidden text steers the model.**
- Mitigation: the model has no write tool, no shell and no secret. Every text that the team, another account, the code, a log or the web controls reaches the model inside a `<data>` block. HTML comments in Markdown and invisible characters are removed, and any `<data` or `</data` in the text is escaped so that it cannot close the block. Of the comments of other accounts the review keeps at most 120,000 characters, an equal share of each when they have more, so that no long one crowds out the rest or makes `checks.json` too long for the test host. `read_page` opens only https addresses, those of the pages and raw files of a repository on GitHub and those that appear whole in the issue, the proposal, the report, a comment of the team or of another account before it, a delivered file already read, or the text or the links of a page already read, and never a page that can show another issue, pull request or discussion of the Fund, such as a list of them, GitHub's own search or a copy in an archive of the web, however its address is spelled and also when another address leads there. The Fund's repository and the bot's own are exceptions, since their pages can tell how a milestone was judged. A page there opens only when its address appears whole in one of these places. The review's own issue opens as soon as one of them names it, and the bot's repository opens like any other when it is the delivery. So an address that the model makes up leads to GitHub, and never to a server on which the team or another account can watch what is asked for. GitHub shows the owner of a repository only counts of the visits to its pages, and the model has no secret to put into an address. One with a blank, a line break, a quotation mark or a bracket is refused, since the bot's comment prints the address of a page that a claim quotes. For the page of a pull request the bot also asks GitHub's API which files it changes, by the repository and the number in the page's address, and their paths stand in the page's own block. For the page of a comparison it asks for the files and the commits, by the repository and the versions in the address. `list_changes` asks GitHub's API the same about a delivered repository, by versions that the model names. They are escaped for the address, and none may hold two dots in a row, which could lead to another path. For a video on YouTube it asks two addresses of `www.youtube.com` that hold only the video's ID, for a post on X one of `publish.x.com` that holds only the account's name and the post's ID, and for a document on Google Docs one of `docs.google.com` that holds only the document's ID. Builds and tests are fixed templates with checked arguments. Code checks every claim, and checks every verdict against the rules for the standing of its claims. The bot's sentences must pass a wording check that refuses links, mentions, quality words and recommendations, and the words an absence claim names, when they have a blank, must hold no recommendation and no letter of another alphabet.
- Where: `Agent.Tools.Common.block`, `teamText`; `Checks.Report.cutOthers`; `Agent.Tools.Read.pageRefusal`; `Verify.Sources.otherFundPage`; `Agent.Tools.Changes.listChangesTool`; `Page.readPage`, `Page.Pull.withChangedFiles`; `Markdown.visible`; `Sandbox.Templates`; `Verify.Claims.verifyClaim`; `Verify.Verdicts.checkVerdict`; `Verify.Wording.checkSentence`, `checkPhrase`; the prompts.
- Left: injected text can still make the bot miss something, pick a true but weak fact, or word a reason within the rules so that it misleads. It can also pick words to quote that recommend a decision: the fold `What the sources say` gives a source's own words beside that source, and the wording check does not hold them. The wording check is a list of words and phrases. It reads full-width and accented letters as plain ones and refuses a sentence with a letter of another alphabet, so a look-alike letter does not hide a word; a digit in place of a letter ("appr0ve") still does. The wording check can also refuse a plain sentence that has the shape of an order, such as one that quotes a merge commit's subject, and the model then words it another way. `read_page` gets a page's text without its media type and reads every page as Markdown, so a page loses what looks like an HTML comment even where its reader sees it, as in plain text, in JSON and in the code that an HTML page shows. It knows the pages that can show another thread of the Fund by their addresses alone, so a copy in an archive whose address does not hold the page's own, or holds it escaped twice or with a step up its path, opens like any other page, and so does a page elsewhere that tells how a milestone was judged, such as `eval/labels.json` in a fork of this repository. It takes the first two parts of a path on GitHub for a repository, so GitHub's own pages, such as the list of an organization's repositories at `github.com/orgs/acme/repositories`, open too. Very many comments before the report leave a small share to each, an adopter's too. Long ones are read again at each turn of a pass, so any account can use up the tokens of the evidence pass with them, and the evidence check then leaves the criteria undecided. The team's own comments have no such limit, and `read_report` gives them first in an answer that is cut at 200,000 characters, so a few very long ones can keep the comments of other accounts from the model. A few long comments of other accounts that are full of quotation marks, each of which takes two characters in the JSON that the model reads, can also push the later comments past its cut at 200,000 characters.

**T14. A grantee makes weak evidence look strong.**
- Mitigation: every claim records whose word its source is (`Independent`, `Harness`, `Grantee`, `Web`) and what it can support (`Observed`, `Failed`, `Stated`, `Unverifiable`). The report and the team's other comments, also those from before it, pages the team controls and lines a test prints are the grantee's word, and only an `Observed` fact can support Met. A comment by another account is only that account's word, since the review does not know whose account it is, and the claim on it names the account. That the bot read the quoted words, on the day of the review, on a page that is itself what an item asks for, such as a hosted manual, or on another project's page that shows the integration or the use asked for, is an `Observed` fact. No page of the Fund's repository counts so, nor one of a repository whose delivered commit the review knows. A delivered commit must be shown to predate the report, by its full hash there or by a time GitHub records; otherwise facts read at that commit are `Stated`. A delivered repository's tag with no release is `Stated` as well: GitHub's list of tags gives no time for it. A run supports Met only when it passed with at least one counted test, or when it was a build and the build passed. A known third party's file on GitHub counts as its word only at `HEAD`, at a branch or a tag that GitHub shows its repository holds, or at a whole commit hash on the repository's default branch. A known third party's raw file on GitHub is just a page, and so is its PDF there, of which the bot opens the raw file. A pull request in a known third party's repository counts as that party's word only when it was merged by the day of the report. A link check of a known third party's file, release or merged pull request counts as its word only while GitHub's API names the repository in a known third party's account that holds no delivered code.
- Where: `Types.Claim`; `Verify.Claims.*`; `Verify.Trust`; `Checks.Delivered` (`targetBeforeReport`); `Verify.Claims.Runs`.
- Left: a line of a README in the delivered code is a fact at that commit, so code lets it support Met alone. Only the instructions and the second pass ask for more, such as a run, a log or an update ID for something that happened on a network. The same holds for a page cited as what an item asks for: code cannot tell whether it is. The team, an account that names the page in a comment before the report or, of a page on GitHub, any account can have written it, also after the report, and can change it after the review. The rules above for a known third party's file or pull request do not hold for it, so code counts a pull request that nobody merged as well, and a file at one of its commits. Only the instructions ask for a merged one. A delivered repository is known by the name that the report links, so a page of one that was renamed counts as another project's at its new name. The page of a package on its registry counts as well, also for a version published after the report, which a `PACKAGE_AT_DATE` claim would show as `Failed`. Partly met and Not met need no `Observed` fact, so code lets them rest on a stranger's words alone: on a comment before the report, on a page of any repository on GitHub, or on what a stranger wrote on a page of a delivered repository, such as an issue, which counts as the team's word. Test counts are read from the log, which the team's code writes, so a suite that prints a passing summary looks like a passing run. A run whose failed tests each show in their own report that they lacked a node, a fresh ledger, Docker, a browser, credentials, a Python module, the network or another service is unverified instead of failed, for the runners whose reports `Sandbox.Output.Reports` reads; the team's code writes those reports too, so a test can print such words to keep its own failure from counting. A known third party's file also counts at a commit that a merge brought into the repository's default branch, though that commit's files were written before review. When the grantee is itself a known third party, such as Digital Asset, what it wrote on a listed host, or in a listed account that holds no delivered code, such as `digital-asset/canton` beside a delivery in `canton-network/splice`, still counts as a third party's word. Work from before the grant can be presented as new: `list_changes` shows the model what changed since the proposal was merged, but by the dates that committers set, and no code check compares the delivered code with the code as it was then.

**T15. The model invents or misquotes a source.**
- Mitigation: a claim is a location. Code opens it and reads the value itself. Before posting, the `verify` job, with no model and no write credential, opens every cited source again, and a verdict whose claim does not read the same way becomes Can't verify.
- Where: `Verify.Claims.verifyClaim`; `Post.Recheck.recheck`; `Job.Verify`.
- Left: the result of a code check that a verdict cites is looked up again by its id, and is not read again at its source. The issue, its comments and the proposal are read again as the `checks` job kept them, so a comment that its author edits or deletes after that is still quoted. A true source can still support a reason more weakly than the reason suggests.

**T16. The posted comment links, tags or formats what it should not.**
- Mitigation: every string from a submission or the model goes through `plain`, which removes hidden characters, escapes Markdown and HTML, and breaks mentions. What a reason of the model holds in single backquotes is shown as code, in which GitHub reads no link, mention or HTML. A link is made only for an address that the second read confirmed, for a page on GitHub that a gate read, for the page on GitHub or on a package registry that a code check names, for the line of the proposal where a criterion starts when the comment cuts its text, for the lines of the report and of the proposal whose amounts of Canton Coin differ, and for the page of the review's own run; every other address, such as that of a link the report gives, is shown as code or as text that GitHub does not link. `Post.Policy.linkProblems` parses the finished comment as GitHub would and fails the job if it links anything else. The main comment mentions nobody. Only the cc comment tags anyone: at most three people, and never a grantee. The writer checks the comment again with its own reader, which also counts a mention that follows a stray backtick.
- Where: `Post.Escape`; `Post.Render.*`; `Post.Policy`; `Write.Check`.
- Left: a confirmed link, or one that a gate or a code check gives, can still point at a page the team controls. A confirmed one can also point at a page of any account that named it in a comment before the report, or whose repository on GitHub the model opened by itself.

**T17. A link check reaches an internal address.**
- Mitigation: HTTP and HTTPS only, and always with GET. Redirects are followed by hand, and before each hop every address the host name resolves to is checked: loopback, private, link-local, carrier-grade NAT and multicast addresses are refused. Bodies are read up to `bodyBytes`. A document asked of a deployment that the report links is read the same way.
- Where: `Http`.
- Left: the name is resolved again when the request connects (DNS rebinding). The configured Scan is read under the same rule, so one at a private address cannot be read.

**T18. A hostile archive or file.**
- Mitigation: delivered code comes from GitHub's archive of the delivered commit, read up to 150 MB. The archive is unpacked by the `tar` and `zlib` libraries: only regular files and folders are written, a path that is absolute or holds `..` refuses the archive, and so does an archive that unpacks to more than 2 GB or holds more than 200,000 entries. Files over 1 MB are not read, except a PDF of up to `bodyBytes`, and paths are resolved inside the tree. The text of a PDF, in the tree or on the web, is read by the `pdf-toolbox-document` library. A PDF gives no text when the reading takes over 30 seconds, when its pages hold over 2 million characters, or when finding the pages, or reading one of them, asks for over 1 GB of memory. Each part of the page tree is read once. What the library says of a file it cannot read is not repeated, since it can hold the file's words. For GitHub's page of a PDF the file is opened, at an address made of the repository, the version and the path in the page's address.
- Where: `Workspace`, `Workspace.Archive`; `Pdf`; `Page.Document`.
- Left: at most `reposPerReport` repositories are kept on the runner's disk, of up to 2 GB each. The text of a PDF also holds words that a person who opens it does not see, such as white ones or those under a picture, and a claim can quote them.

**T19. The model misbehaves.**
- Mitigation: code caps turns, tool calls and tokens per pass, and before each turn checks that the turn, priced at the dearest rates with a full answer, still fits the review's budget. A model without a price in `config/prices.json` is never called. Past the review's deadline no turn starts.
- Where: `Agent.Loop.runPass`; `Agent.Pass.turnCost`, `overBudget`; `Agent.Budget`; `config/limits.json`, `config/prices.json`.
- Left: the quality of verdicts, which the held-out evaluation and the reviewers' `/wrong` marks measure.

**T20. The bot's own teams bias the measurement or Milestone 3.**
- Mitigation: a `/wrong` mark counts only when a listed reviewer outside both teams and outside the grant makes it. Measurement runs post nothing and never write to the board. The exclusion ledger keeps the issues that either team has read or run the bot on out of the draw, and `dfreview eval guard`, run in CI, fails when a held-out number appears in the prompts, knowledge, criteria or config. The grader records their own verdict before seeing the bot's. The Milestone 1 measurement counts neither team's milestones nor a run that names nobody or whose starter the Fund's lists make staff of either team, except this grant's own review.
- Where: `Marks.summarize`; `Eval.Ledger`, `Eval.Draw`, `Eval.Guard`; `Eval.Sheet`; `Eval.Composition`; `.github/workflows/ci.yml`.
- Left: the guard sees numbers only. A lesson from a held-out issue that is written down without its number is covered by a rule in `docs/calibration.md` instead. A local run's starter is the `--actor` it names, and a team member whom the Fund's lists leave out is not seen as staff.

### The test host

**T21. Code from a delivery breaks out of its container.**
- Mitigation: every container that runs a team's code runs under gVisor, and a session opens only when the runtime is `runsc` or `runsc-<name>`. Each such container runs as user 1000, with no capabilities, `no-new-privileges`, a read-only root and no keys in its environment.
- Where: `Sandbox.Docker.runtimeRefusal`, `containerArgs`; `Sandbox.Session.runSession`.
- Left: an escape needs a bug in gVisor and then one in the host kernel. The runtime check reads only the runtime's name, so an operator who registers another program as `runsc` defeats it.

**T22. Code from a delivery reaches the network.**
- Mitigation: phase 1 runs on an internal network whose only exit is the session's proxy. The proxy allows CONNECT only to port 443 of approved hosts, checks the TLS name, never decrypts, and refuses bare IP addresses and private addresses. The egress firewall allows only DNS to the resolvers and TCP 443 to public addresses. Phase 2 has no network, or only the review's LocalNet. When a fetch fails, the run's result names the hosts the proxy refused.
- Where: `sandbox/egress/squid.conf`, `sandbox/egress/approved-hosts.json`; `Sandbox.Proxy`, `Sandbox.Proxy.Logs`; `Host.Admin.Egress`.
- Left: `github.com` and other approved hosts, such as the npm registry, serve and accept anyone's files, so code in phase 1 can fetch or send through them; the container holds nothing secret. A host refused during a fetch that ended well is named nowhere.

**T23. The proxy is taken over.**
- Mitigation: Squid runs under gVisor as user 65534, with no capabilities and a read-only root. The egress firewall still allows only DNS and TCP 443 to public addresses.
- Where: `Sandbox.Proxy.proxyCreateArgs`; `Host.Admin.Egress`.
- Left: a proxy that is taken over can reach any public host on port 443 for the rest of its session, and can leave its downloads out of the log that the session's limit is counted from.

**T24. LocalNet runs under runc, and a run talks to it.**
- Mitigation: one fresh LocalNet per review, at one pinned Splice version, from a compose tree checked against pinned SHA-256 sums, with images by digest. A run is never on LocalNet's own network. It joins the session's run network, which is internal and gives the host no address, and which only LocalNet's canton, splice and nginx containers join, at fixed addresses. Postgres and the web UIs are not on it. Before any code of a delivery runs there, a probe in a gVisor container on that network must show that the three services answer and that Postgres, the network's gateway, the host and the internet do not; a failed check means no run uses the LocalNet. The session also reads both networks' options back from Docker. A run's own variables can be given only values of `localnet.env`, by name, and LocalNet's tokens are made from its public development secret and protect nothing.
- Where: `Sandbox.Localnet`, `Sandbox.Localnet.Tree`, `Sandbox.Localnet.Attach`, `Sandbox.Localnet.Provision`; `Sandbox.Templates.localnetExports`; `sandbox/localnet/`.
- Left: LocalNet's containers run under runc and parse what a run sends them, so a bug in Canton, Splice or nginx that a run can reach is a way from a team's code to the host's kernel without gVisor in between. Nothing limits what LocalNet's containers write into their own layers. The settings of LocalNet's own containers (no published port, the cgroup parent) come from the compose override and are not read back. See `TODO.md`.

**T25. A run exhausts the host.**
- Mitigation: per container, 4 CPUs, 8 GiB of memory, 4,096 processes, a 2 GiB `/tmp`, 15 minutes a step and a 50 MiB log, cut while it is written. Per session, 60 minutes or until 30 minutes before the review's deadline, whichever comes first, 240 minutes of CPU time over all its containers, 15 GiB of downloads, and a disk of its own. All runs together sit in one systemd slice with CPU, memory and task limits. Before each step the session reads its CPU time from the slice's `cpu.stat` and its downloads from the proxy's access log, and it starts no step once one of the limits is reached. After a step that failed it reads how full the disk is, and the log of a build and test step ends with how full its `/tmp` was. A failed run is unverified when either was full then, whatever else its log says. A reaper removes whatever sessions past their deadline left behind.
- Where: `config/limits.json`; `Sandbox.Docker`, `Sandbox.Session`, `Sandbox.Session.Usage`, `Sandbox.Proxy.Logs`; `Sandbox.Disk`, `Sandbox.Output.classify`; `Host.Admin.Slice`, `Host.Admin.Reap`.
- Left: one step can take a session past either limit, by what it uses in its own 15 minutes. Squid logs a download when its connection closes, so the download of a fetch that was stopped can count late or not at all. An access log that cannot be read counts as no download, so the downloads then have no limit. On a host that does not show the slice's `cpu.stat`, the CPU time has no limit, and the session says so on standard error. What a crashed session left running counts towards the next session's CPU time until the reaper removes it. So does a LocalNet that `dfreview-host localnet open` started, as long as it is up. Logs other than the proxy's are kept outside the session's disk. A disk that `df` does not show counts as not full, which the session says on standard error, and a log that was cut at 50 MiB does not end with how full `/tmp` was. A team's code can fill the disk or `/tmp` on purpose, or print a line that says `/tmp` was full, to keep its own failure from counting.

**T26. The orchestrator is attacked through its input.**
- Mitigation: the orchestrator calls `docker` with argument lists and never uses a shell on the host. The plan sent to the host holds no commands. It is the text of `start.json`, `checks.json` and `queued.json`, from which the host takes the delivered commits, the package versions the report claims and the runs named by template and arguments, and it checks and quotes these itself. The name of a Rust package that did not build is read in a run's log. It goes into the command of a rerun only when the project's lock file has it as the name of one of the project's own packages, and when it holds only letters, digits, dots, dashes and underscores. A log that the proxy wrote is read only when it is a plain file, without following a link, and at most 16 MiB of it at a time.
- Where: `Sandbox.Plan`, `Sandbox.Templates`, `Sandbox.Shell`; `Sandbox.Session.Run` (`restOf`); `Sandbox.Proxy.Logs`; `Dfreview.Process`.
- Left: the orchestrator runs as root and parses the plan's three files, container output, proxy logs and, when it plans the runs, the delivery report's text for package names, the delivered repositories' build files and the workflows of those with a Rust project; a bug there has root's reach.

**T27. Someone sends the host a plan, or the host forges a result.**
- Mitigation: a plan needs a valid token whose audience carries the plan's digest. The host signs its result with its Ed25519 key over the result's canonical JSON with a fixed context, and the result names the issue, the run and the plan's digest. `assess` and `verify` use a result only when a key listed in `config/test-host.json` signed it for this plan.
- Where: `Host.Server`, `Host.Oidc`; `Sandbox.Signing`; `Job.Verify`; `config/test-host.json`.
- Left: a host that is taken over can sign anything under its key.

### Supply chain and the bot's own code

**T28. A compromised package or action.**
- Mitigation: every job that runs the bot's code builds it with Nix from `flake.lock`, which pins nixpkgs and so every Haskell package. Every `uses:` names a full commit SHA.
- Where: `flake.nix`, `flake.lock`; the two templates.
- Left: the build fetches from `cache.nixos.org` and runs in each of those jobs. A pinned package that is already malicious therefore runs in every job that builds it: in the model jobs, where the model key is present, and, if it is one of the writer's 15 packages, in the writing jobs, where the writer holds the App token.

**T29. A compromised image or toolchain in the test environment.**
- Mitigation: the run and proxy images are built with Nix from pinned inputs; containers start from the images that `sandbox/images.json` pins, found by id or by tag and identity (`Sandbox.Images`); LocalNet's images are pinned by digest.
- Where: `sandbox/nix/`, `sandbox/images.json`; `Host.Admin.Images`; `sandbox/localnet/`.
- Left: a pinned input that is already malicious changes run results, and runs under gVisor like a team's code.

**T30. A compromised bot commit.**
- Mitigation: nothing in this repository runs in the Fund's workflows until the Fund changes `REVIEWER_SHA` by pull request, under code-owner review. Every job that runs the bot's code refuses a value that is not a full SHA.
- Left: once pinned, a harmful commit decides what every job does, the writing jobs included. The test host takes only a plan whose `start.json` names the commit the host itself was built from (`Host.Plan.commitRefusal`), so the host and the jobs run the same commit. Both learn their commit from the Nix build (`DFREVIEW_TOOL_COMMIT`), and a harmful commit could name another.

## Fails closed

- The board writes nothing when a name does not resolve, a read fails or is incomplete, or the issue has no item on the board or more than one. The `publish` job then fails, with the review posted.
- A model without a price is never called.
- A session does not open when the runtime is not gVisor's.
- A session runs nothing unless Squid's cache log shows that it started with the check of TLS names.
- A claim that does not check is dropped, and a verdict without an accepted claim becomes Can't verify.
- A gate error becomes unknown, and gates never stop a review.
- Without model access, the report has the code checks and gates and says that the AI review did not run. A run whose AI review did not happen through no fault of the team is not charged (`Post.Input.wasRefunded`).
- A tagging list with a pattern that does not compile is refused.

## How misuse would show

- Every Status change shows in the issue's timeline with its actor.
- The bot comment names the model and the bot's commit.
- Each review keeps its artifacts for 90 days. Run logs of the Fund's workflows are public.
- The logs of a test session's runs are kept with their SHA-256 in the signed result, and the sandbox job publishes those that it could fetch as an artifact.

## What the SIG should check

GitHub settings:

1. The App has exactly `issues: write`, `metadata: read` and `organization_projects: write`, no webhook, and one installation, on `canton-dev-fund`. Question 21 of `docs/committee-questions-m1.md` asks who creates it and holds the key.
2. The App key is only in `dfreview-write` and the model key only in `dfreview-model`. The environments allow deployments only from `main`. Decide whether admins may bypass them.
3. Branch protection on the Fund repository's `main` requires code-owner review.
4. No workflow of the Fund repository restores an Actions cache (T6).
5. No service besides the test host trusts the Fund repository's OIDC tokens (T12).
6. A spend limit on the model key's workspace (T10).

The workflow files:

7. `permissions: {}` at the top, and each job's permissions as in the table.
8. Only `start-write`, `publish` and `ack` name `dfreview-write`, and they run only `dfreview-write`.
9. No job holds both the model key and a write credential.
10. Every `uses:` names a full SHA, and `REVIEWER_SHA` is a full SHA, the same in both files.
11. No event text inside `${{ }}` in a `run:` script, and `ack` and `dispatch` check every value they take from `classify` (T5).
12. The digest of every artifact that a later job reads is a job output, and every consumer is given it (T8).

The bot at the pinned commit:

13. The code that runs with the App's tokens: all of `writer/`, and `config/board.json` (T9, T11).
14. `Trigger`, `State`, `People` and `Grantees` (T1 to T4).
15. `Agent.Tools.*`, `Verify.*`, `Post.*` and `Http` (T13 to T17).
16. The bot repository's `main` requires a review, and CI (tests, lint, `eval guard`) is a required check (T30).

The test host:

17. A dedicated host or virtual machine, or a list of what else runs on it (T21).
18. `DFREVIEW_RUNTIME` names a gVisor runtime whose binary is gVisor's `runsc` (T21).
19. The egress firewall, the slice and the reaper are installed (`dfreview-host check`) (T23, T25).
20. Who can log in as root (T26), and where the signing key is kept (T27).
21. The approved hosts (T22), and LocalNet's isolation on its first run there: the probe's output in `localnet-probe.log` (T24).

## Versions under review

| What | Pinned by | State |
|---|---|---|
| The workflow files and Fund-side lists | a commit of the Fund repository | templates in `fund/workflows/`, not installed |
| The bot: code, prompts, knowledge, criteria, config, sandbox files | `REVIEWER_SHA` in both workflow files | not set: the templates carry the zero placeholder |
| Haskell packages and tools | `flake.lock` at that commit | nixpkgs `e713fda5`, GHC 9.12 |
| Actions | full SHAs in the workflow files | `install-nix-action` v32.1.0, `upload-artifact` v7.0.1, `download-artifact` v8.0.1, `create-github-app-token` v3.3.0 |
| The model | `config/limits.json` and `config/prices.json` | `claude-opus-5-6` |
| Run and proxy images | image ids and identities in `sandbox/images.json` | built with Nix by `dfreview-host setup images` |
| LocalNet | `sandbox/localnet/` | pinned Splice versions with their bundles and image digests |
| The host, the App, the environments | settings outside the repositories | the host is set up, the App and the environments are not |

## Result of the review

**The Security SIG has not reviewed the workflow yet.** When it has, a pull request fills in this table.

| What | Result |
|---|---|
| The commit of this repository that was reviewed | none yet |
| Who reviewed it for the SIG | nobody yet |
| Where the SIG published its result | nowhere yet |
| What the SIG asked for | nothing yet |
| What was changed for it, and in which commit | nothing yet |
