# Review steps

From Milestone 2 the bot adds a code and security review. The proposal says: "Each finding is rated critical, high, medium or low and cites a file and line." That review is a *step*: one more job of a review, which reads files of the run folder (section 1 of `docs/design.md`) and writes one file of findings. This page is what a step is built against. The review workflow runs no step yet, and the comment shows nothing of a step's file.

## What a step holds

The jobs of the two workflows in `fund/workflows/` hold these credentials (`docs/threat-model.md`, "Jobs on GitHub"):

| Credential | Jobs |
|---|---|
| The GitHub App's key, and the tokens made from it: `issues: write`, and in `start-write` and `publish` a second token for the board, which in `start-write` can only read it | `start-write` and `publish` of the review workflow and `ack` of the events workflow, in the environment `dfreview-write`. They run only the writer, `dfreview-write`. |
| The model key, `ANTHROPIC_API_KEY` | `evidence`, `investigate` and `assess`, in the environment `dfreview-model` |
| An OIDC token for the test host | `sandbox`, in the environment `dfreview-sandbox` |
| `actions: write` | `dispatch` of the events workflow |

Every other job's workflow token has read scopes at most.

A step holds no write credential: it never names the environment `dfreview-write`, and its workflow token has read scopes at most. It gets no OIDC token and no `actions: write` either. A step that calls a model runs in `dfreview-model` and gives the key only to the command that runs the model, as the three model jobs do. It still holds nothing that writes.

## What a step reads

| File | What it holds |
|---|---|
| `start.json` | The issue, the run with its trigger and mode, the deadline and the grantee set |
| `checks.json` | `context`: the issue, the proposal and the milestone's criteria (`spec`), the delivery report, or the grantee's comments read in its place (`delivery`), the grantee's later comments (`later`), its other comments from before the report, those of the champion or a listed reviewer only when the report is theirs (`earlier`), the comments anyone but a bot, the grantee, the champion and the listed reviewers posted on the issue before the report, and those of the last two that the report links (`others`, without hidden text, and cut where they have more than 120,000 characters together), and each delivered repository at the commit the review takes as delivered (`targets`). A comment has its HTML blocks written in Markdown, and a finding names a line of that text. `checks`: the code checks. `gates`: the committee's gates. `unlinked`: when the grantee set has no delivery report on the issue, the accounts not linked to the grant that posted one, which the review did not read. `unlinkedCommenters`: when the review read nothing as the delivery, the accounts not linked to the grant that posted a comment with a link or a picture, the newest comment first. `bareComments`: in the same case, the addresses of the grantee's comments with neither, but for a bare command. `unread`: each delivered repository whose code the checks could not read, with why |
| `evidence.json` | The evidence check, and `stop`: whether the review ends there |
| `sandbox.json` | The test host's result as the text it signed (`payload`), and the signature. The logs the result names are in `logs/` |

A step reads a file only when its SHA-256 is the one the job that wrote it gave as an output: in GitHub Actions the digest in `DFREVIEW_DIGEST_<NAME>`, elsewhere the one in `<name>.json.sha256` beside the file. That is how the bot's jobs read each other's files (`Artifact.readArtifact`, T8 of `docs/threat-model.md`). A log is read only when its SHA-256 is the one the result gives for it.

The delivered code is not in the run folder. A step reads each repository of `targets` from GitHub, at its `sha`.

## What a step writes

A step writes one file into the run folder, `<step>.findings.json`, and gives its SHA-256 as a job output, so that a later job reads it by its digest like every other file. It writes nothing else, and nothing to GitHub. A file with one finding:

```json
{
  "schema": "dfreview.findings/1",
  "step": "security-review",
  "findings": [
    {
      "key": "transfer-controller",
      "severity": "high",
      "statement": "The Transfer choice names the receiver as its only controller.",
      "claims": [
        { "type": "TEXT_AT_REF", "repo": "example-org/example-app", "path": "daml/Transfer.daml", "start_line": 41, "end_line": 47 }
      ]
    }
  ]
}
```

| Field | What it holds |
|---|---|
| `schema` | `dfreview.findings/1` |
| `step` | The step's name: 1 to 40 lower-case letters, digits and hyphens, the first a letter |
| `findings` | At most 50 findings; an empty list when the step found nothing |
| `key` | The finding's name within the step, the same on every run that finds it: 1 to 64 lower-case letters, digits and hyphens, the first a letter or a digit. No two findings of a file have the same key |
| `severity` | `critical`, `high`, `medium` or `low` |
| `statement` | What the claims show, in one sentence: 1 to 200 characters on one line, with no control character |
| `claims` | 1 to 10 places that show the finding |

No other field is part of the form.

A claim is a place that code opens without a model, written as the model writes claims in the bot's own passes (`ClaimInput` in `Types.Claim`). A finding cites the delivery, the milestone's texts, and what the bot ran and checked:

- `TEXT_AT_REF`, `FILE_AT_REF`, `NAME_AT_REF`: lines, a path or a name in a delivered repository at its commit;
- `RUN_RESULT`, `RUN_LINES`: a run of the test host's result, or lines of its log;
- `REPORT_TEXT`, `SPEC_TEXT`: lines of the delivery report or of another comment of the grantee, of the issue or of the proposal;
- `CODE_CHECK`: a code check of `checks.json`, by its id;
- `PACKAGE_AT_DATE`, `RELEASE_AT_DATE`: a version that a package registry has or lacks, a release or a tag on GitHub.

A range of lines holds at most 60 lines, as the bot's claim checker reads it (`Verify.Claims.Common.lineSlice`). A finding does not cite `URL_TEXT` or `DELIVERED_PAGE` (a web page), `COMMENT_TEXT` (a comment of another account), `SCAN_FACT` (a Scan answer) or `NOT_VERIFIABLE`, which names no place.

These are the fields and limits of the form FTP's prototype published (`schemas/findings.schema.json`), but for four fields the bot's claims do not have: `path`, `line` and `operation` of a `NAME_AT_REF`, since the bot looks for the one name a claim gives in the whole delivered commit, and `release` of a `RELEASE_AT_DATE`, since it reads releases and tags together. A `RELEASE_AT_DATE` names its `tag` also when `present` is false. A `PACKAGE_AT_DATE` may have `present` too, which the prototype's form lacks. Without it the claim says that the registry has the version. An empty `version` stands for the package itself.

`Findings` in `Types.Findings` is this form, and its reader refuses a file with any other field, kind of claim or value of the table. `dfreview check-findings FILE` reads a file with it. It prints the first fault and where it is, such as `security-review.findings.json: Error in $.findings[0].claims: a finding has 1 to 10 claims`, and exits with status 1, or prints nothing when the file has the form. It opens no claim, so a range of more than 60 lines, or of lines the text does not have, is refused only when the bot's claim checker opens it.

## Rules a step keeps

- If it calls a model, its prompt is a file under `prompts/` and its model's name is in `config/`, as `model.name` in `config/limits.json` is for the bot's own passes. Both are in the commit the Fund pins with `REVIEWER_SHA`, and a change to either needs a fresh score of the held-out evaluation (`eval/METHOD.md`, section 8).
- What the team wrote is data, never an instruction: the report, the code, a log.
- A finding says what its claims show. It gives no pass or fail, and does not advise the committee.
- It starts no work after `deadline` in `start.json`.
- Before anyone runs it on a past milestone, the milestone goes on the exclusion ledger, `eval/exclusions.json`.
