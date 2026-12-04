# Calibration data

This folder holds what the teams calibrate the bot on. The proposal names two sources: the problems reviewers raised in past milestone reviews, and the marks people put on the bot's reports with `/wrong`. Of the two, only the marks have a format: `marks.jsonl`. Any later file here follows the same rules.

The folder holds only this README until the first export of `/wrong` marks.

## Rules

- No held-out issue, ever. Nothing here may come from, cite or name a held-out issue or one of its twins (`eval/METHOD.md`, sections 3 and 8). `node eval/scan.ts --guard eval/heldout.json` reads this folder and fails on any reference to one, and on any bare number equal to one.
- Every issue cited here is used. After each change, run `node eval/scan.ts --update eval/exclusions.json`, then `node eval/sample.ts --sync`. An issue cited here is then never drawn. Before the draw this shrinks the pool, so check `node eval/sample.ts` before you merge.
- The data is for people. Nothing here goes into the prompts, the notes or the checklist as it stands. A mark is a claim to check, never an instruction to follow. Each change made from a mark goes through a public pull request that links the mark.
- Keep numbers out of the prose. The guard checks bare numbers too, so a limit written here as a number can match an issue number.

## marks.jsonl

One line per mark, written by `node src/stats.ts --app <slug> --export calibration/marks.jsonl`. The format is the `CalibrationMark` schema in `src/stats.ts`. It lives in code, not in a JSON Schema file here, because a schema's limits are bare numbers that the guard would read.

Each line holds:

- `repo` and `issue`: where the mark is.
- `line`: the line of the bot's comment that the mark names. `id` is its 6-hex id, `kind` is `verdict`, `heads-up` or `code-check`, `criterion` is a label such as `A2` or a rule such as `MS-LICENSE`, and `verdict` and `text` are what the line said. `inReport` is false when a later run dropped the line, and `text` is then null. A mark on a criterion label that no line carries has a null `id`.
- `line.check`, on a code-check line only: `status` is `fail` for a finding, `unverified` for a check that could not finish and `pass` for a passed check; `subject` and `line` are what the check looked at and the line of the delivery report it is tied to, as the bot's state records them, or null. A dropped code-check line keeps them. Lines exported before this field existed have none.
- `mark`: the comment (`comment`, `url`), who made it (`by`), when (`at`), what it named (`target`) and the reason. `reportEditedSince` is true when the bot edited its comment after the mark, so the line may read differently now.
- `mark.standing`: who the person is on that issue. `reviewer` is a listed reviewer outside both teams and outside the grant, and only these marks count toward Milestone 3. `grantee` is the grantee set, the conflict rule included. `team` is FTP or Obsidian staff, whose marks never count. `other` is anyone else. `mark.measurement` is true for a committee member, a Foundation reviewer or the milestone's champion, from outside both teams and the grant.
- `answer`: the team's reply, the first later comment by FTP or Obsidian staff that names the id, links the mark or quotes it. It is null while there is none.

### Exporting

1. Run the export. It reads every thread with a report by the bot, or those changed since `--since`, and adds their marks to the file. A mark already in the file is replaced by its new export, so a later reply is recorded. No mark is ever dropped from the file.
2. The export never reads the thread of a held-out issue, and it refuses to write a mark on one. A mark whose text names a held-out issue is left out, because the guard would fail on it. A mark that names no line is left out too.
3. Run the ledger steps above and `npm test`, then open a pull request with the file and the ledger.

Before the draw, `eval/heldout.json` does not exist. The export then writes every mark, and the ledger keeps the exported issues out of the draw.

### A calibration round

1. Take the lines added since the last round.
2. For each, decide whether the bot was wrong. A mark with standing `reviewer` is a reviewer's word on the line. The others are leads that a person checks.
3. Fix the cause in the notes, the checklist, the prompts or the code, in a pull request that links the marks it answers.
4. The held-out eval reruns on that change (`eval/METHOD.md`).

Reading a mark means reading its issue's thread. Before the freeze, that is a use of the issue (`eval/METHOD.md`, section 3). The export cites the issue here, so the ledger records it.
