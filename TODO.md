# TODO

This file lists what is known to be unfinished, untested, or below the standard set in `docs/design.md`.

Most of the code was first written by fast language models, working from a fixed set of types and interfaces, and was then reviewed by hand. The review concentrated on the parts where a mistake would do the most damage: the writer, the posting policy, the verify job, the model loop, and the code that connects the jobs. It found real defects in every one of those parts (see the last section). Please treat the parts listed under "Not yet reviewed line by line" with corresponding caution.

## Not yet run against real systems

Everything in this section builds, and its pure functions have unit tests. None of it has been run end to end.

- **The test environment** (`Sandbox.Session`, `Sandbox.Proxy`, `Sandbox.Localnet`, `Job.Sandbox`). It has never been run against Docker and gVisor. Known gaps:
  - A run's working folder (`<run folder>/sandbox/<run id>`) is not deleted when the session ends, and its files are owned by the container's user.
  - A log is truncated only after its phase has finished. A build that writes output continuously could fill the disk before it reaches its time limit.
  - The host names of a LocalNet are not passed to the test container (`networkHosts` is always empty), and no test parties are created.
  - The proxy's access log is not read. When the proxy blocks a download from an unapproved host, the result does not say which host was blocked.
- **The test host service** (`Host.*`, `dfreview-host`). It has not been run behind TLS or with a real GitHub OIDC token. It keeps its queue of plans in memory, so a restart loses them.
- **The model passes** (`Agent.*`). The loop has been tested only with a scripted stand-in for the model. No request has been sent to the real API. The prompts were rewritten to match the simplified verdict rules and have not been calibrated.
- **The writer** (`Write.*`, `Board`). It has never been run with a GitHub App token. The GraphQL queries for the project board have never been sent to GitHub. The same is true of the GraphQL queries in `Gates.Board` and `Gates.Facts.readOpenPulls`.
- **Event routing** (`Job.Route`). It has not been run on a real event payload or as the daily pass.
- **The workflows** (`fund/workflows/` and `.github/workflows/ci.yml`). They have never been run in GitHub Actions. They rely on YAML anchors.
- **`nix build`** works locally. An optimized build, with its tests, takes about six minutes. The workflows build the bot in every job, so they will need a binary cache to be practical.

What has been run: `dfreview review 554 --dry-run` with the model switched off, against the Fund's public repository. This exercised the start, checks, evidence, verify, publish (dry run) and manifest jobs.

## Open questions and known differences

- **Model credentials.** The prototype used workload identity federation and stored no API key. This version reads `ANTHROPIC_API_KEY` from the `dfreview-model` environment.
- **The proposal reader accepts too much.** On issue 554 it treated "Estimated delivery: Month 1.5" and "Estimated effort" as deliverables, because the bullets in that section have no label. `Spec.Criteria` needs to be tuned against the Fund's real proposals.
- **A code check that throws an exception is silently dropped** (`Job.Checks.safeChecks`). It should produce a note or an "unverified" check instead.
- **Gate sources are shown as inline code rather than links.** Only the sources of confirmed claims are linked.
- **Absence claims have an undocumented blind spot.** A claim that a name appears nowhere in the code (`NAME_AT_REF` with `present: false`) searches only text files outside `node_modules`, `target`, `dist`, `build` and `vendor`. The comment does not say so.
- **`Sandbox.Signing.signResult` does not fail on a malformed key.** It returns an unsigned result instead.
- **The "cc" comment is detected by exact text.** On a rerun, the writer avoids posting a duplicate only if the text is identical.
- **The manifest's outcome is misleading for a run without the model.** It records `could-not-finish`.
- **A measurement can see text written after its cutoff.** If a comment was posted before the cutoff and edited afterwards, the bot reads the edited text. The prototype read the comment's edit history instead.
- **Marks cannot be exported.** `dfreview marks` prints counts only; the prototype also wrote a `marks.jsonl` file.
- **The randomness beacon's BLS signature is not verified.** `eval/METHOD.md` describes what is checked instead.
- **The prompts have not been edited for clarity.** They keep some of the prototype's unusual phrasing (for example "carries a Met"). Edit them together with the first calibration round, since any change to a prompt needs a fresh evaluation score.
- **The wording of the bot's comment has been edited only in a few places.** Most of it follows the prototype, and some sentences are still awkward.

## Not yet reviewed line by line

- `Evidence.Signals` (978 lines). It contains one keyword-based test for each signal in the evidence checklist. This was also the least stable code in the prototype. It should become a table.
- `Evidence.Artifacts`, `Eval.Sheet`, `Eval.Score`, `Eval.Draw` and `Board`.
- `Checks.*` (the eight check rules), `Gates.Vote`, `Gates.Champion`, `Sandbox.Plan.*` and `Sandbox.Output`.
- `Agent.Tools.Read` and `Agent.Tools.Decide`.

## Below the standard of docs/design.md

- Several modules are well over 250 lines: `Evidence.Signals` (978), `Evidence.Artifacts` (504), `Eval.Score` (487), `Eval.Sheet` (471), `Board` (471), `Agent.Tools.Read` (426), `Job.Checks` (410), `Agent.Loop` (360) and `Eval.Draw` (352).
- There are two functions that find `@mentions`: `Write.Check.liveMentions`, which is hand-written so that the writer has few dependencies, and `Markdown.mentions`.
- In `Verify.Claims.*`, each function is called only after a dispatch on the claim's constructor, yet matches on the constructor again and has an unreachable fallback case.
- Imports are not in a consistent order, and no formatter has been run.
- `Sandbox.Session.onePhase` and `Sandbox.Docker.containerArgs` take many positional arguments.

## Defects fixed during review

These are recorded so that a reader knows what kinds of mistakes to look for in the unreviewed parts.

- `Job.Verify` wrote the comment without the marker and the state line, so the posting policy would have rejected every comment.
- `Job.Evidence` wrote the wrong record to `evidence.json` and never set the `stop` output.
- `Agent.EvidencePass` loaded the knowledge pack through a function whose body was `error`.
- `Agent.Loop` never counted tool calls, so the limit on tool calls had no effect.
- `Job.Investigate` and `Job.Assess` never added the cost of a pass to the running total, so the passes did not share one cost limit.
- `Workspace` tried to rename the first folder of an unpacked archive across file systems. It now unpacks next to the destination and renames the result into place.
- `Gates.Facts.readOpenPulls` sent one request for every open pull request. It now sends one GraphQL query per hundred pull requests.
- `Registry.packagePath` rejected every crate name and every PyPI name.
- `Post.Policy.filterLinks` and the code that writes the comment disagreed about how a link is written. `filterLinks` has been replaced by `linkProblems`, which parses the finished comment the way GitHub would and reports any link that is not allowed.
- The blocks of the comment were joined without blank lines, so separate paragraphs ran together.
