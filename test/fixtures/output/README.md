# Test logs and the counts expected of them

`Dfreview.Sandbox.Output.CountsSpec` reads `cases.json`. Each case is the log of a test run, and the counts of passed, failed and skipped tests that the bot must read from it. A case whose `counts` is `null` is a log with no summary the bot knows, from which it must read no count.

## Where the logs come from

They are every log that the tests of FTP's TypeScript prototype give to its `testCounts` function (`src/milestone/sandbox/output.ts`), and the counts are what that function returns, at the prototype's version 0.2.0. The prototype's tests build most of the logs in code, so they were recorded: `record.patch` makes `testCounts` append each log and its result to the file named by `DFR_RECORD`. To record them again, apply the patch to a copy of the prototype and run its sandbox tests there:

```sh
patch -p1 < record.patch
DFR_RECORD=/tmp/counts.jsonl OFFLINE=1 DFREVIEW_SKIP_STALE_CHECK=1 \
  node --import ./test/support/pages-double.ts --test 'test/sandbox/*.test.ts'
```

The 462 recorded calls hold 349 different logs. A case is named after the first eight characters of the SHA-256 hash of its log. The 19 logs longer than 20,000 characters are left out: they test how the prototype bounds its work on a huge log, not what it counts.

## What the cases cover

The summary lines of cargo, pytest, node:test (in both of its report formats), jest, vitest, mocha, Maven's surefire, sbt, Gradle (a line for each test, with tasks and retries), `go test` (with and without `-v`) and `dpm test`; the prefixes that pnpm, Yarn, turbo and concurrently put before each line of a package's output; a build's own summary before the tests'; and tests that print that they skipped their work and then pass.

## What the comparison showed

The bot's first reader of these lines agreed with the prototype on 173 of the 330 cases. It did not read vitest, node:test, mocha or sbt at all, did not take off a runner's prefix, and counted some of Gradle's, cargo's and jest's lines twice. It was replaced by a port of the prototype's rules.
