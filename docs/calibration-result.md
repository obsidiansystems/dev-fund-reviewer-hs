# Calibration result

The grant proposal says that the teams will calibrate the bot on the problems that reviewers raised in past milestone reviews. This page says what the bot was run on, what its comments got right and wrong there, and what was changed for it. The rules for this work are in [calibration.md](calibration.md).

The numbers serve to repair the bot. They are no score of it, since the milestones were chosen and nobody from outside the two teams graded the comments. The measurement with an outside grader follows [`eval/METHOD.md`](../eval/METHOD.md).

## What was run

Twelve past milestones of other grants are set aside for this, the category `backtest` of [`eval/exclusions.json`](../eval/exclusions.json). None of them can be held out. The ledger also records that one of the two teams is named as a user of 221, 274, 313 or 388, or posted feedback on it. The Fund's reviewers accepted seven of them and sent five back.

Each review ran with the model and the test environment, in the mode `measure`. That mode posts nothing and goes on where a normal review stops for missing evidence. The gates were left out, since they read the issue as it is now. Each review read the issue as it stood at the first delivery comment, so it could not see what the reviewers wrote later. The pages that a report links were read as they were on the day of the run.

The first round covered all twelve. The second round ran five of them again with the repairs. On 388 it showed that the bot had read a commit seven weeks older than the report, so that was repaired too and 388 ran twice more.

## How the comments were read

A session of a language model held each comment against the issue, the code and pages that the review had recorded, the logs of its runs and what the reviewers had written. A second session saw these judgements. It judged again each verdict, each finding, each line called wrong or not useful and at least one in three of the others, and its word stands.

- A step is something that a reviewer did or asked for on the issue. It is covered when the comment gives the same fact or asks for the same thing.
- A line of the comment is right when the sources bear out all of it. One wrong half makes the whole line wrong. A line that is true and tells a reviewer nothing new is not useful.
- A verdict is a line on one of the milestone's own items.

## The first round

| Issue | The reviewers | Steps | Covered | In part | Not covered | Lines | Right | Wrong | Not useful |
|---|---|---|---|---|---|---|---|---|---|
| 221 | accepted | 5 | 0 | 5 | 0 | 48 | 39 | 7 | 2 |
| 274 | accepted | 5 | 1 | 3 | 1 | 92 | 80 | 10 | 2 |
| 313 | accepted | 6 | 2 | 0 | 4 | 34 | 31 | 1 | 2 |
| 388 | sent back | 6 | 1 | 3 | 2 | 19 | 19 | 0 | 0 |
| 446 | sent back | 19 | 7 | 3 | 9 | 27 | 22 | 2 | 3 |
| 478 | sent back | 9 | 3 | 4 | 2 | 67 | 58 | 9 | 0 |
| 538 | accepted | 4 | 3 | 0 | 1 | 30 | 28 | 0 | 2 |
| 539 | accepted | 4 | 2 | 2 | 0 | 31 | 25 | 4 | 2 |
| 554 | sent back | 9 | 8 | 0 | 1 | 55 | 45 | 3 | 7 |
| 555 | accepted | 5 | 2 | 1 | 2 | 62 | 56 | 3 | 3 |
| 558 | accepted | 4 | 2 | 0 | 2 | 34 | 33 | 0 | 1 |
| 789 | sent back | 4 | 0 | 2 | 2 | 35 | 30 | 3 | 2 |
| All | | 80 | 31 | 23 | 26 | 534 | 466 | 42 | 26 |

Of the 100 verdicts among these lines 77 were right. Of the 26 steps that were not covered, 11 came after the first delivery comment and 5 need a device, a live service or a person. The other 10 are gaps of the bot. It missed 4 of them, and 6 are things that it does not do.

In ten of the twelve the evidence check found something missing that stops a normal review, which then asks for it before it judges any item. The reviewers accepted five of these ten milestones, 221, 274, 538, 539 and 555.

The next table sets what a reader of each comment would have taken from it beside what the reviewers decided.

| Issue | The comment | Why it differs from the reviewers |
|---|---|---|
| 221 | No item met in full | A page is read without its scripts, the API needs a key and push notifications need a phone |
| 274 | Three of fourteen items met, and evidence called incomplete | Go tests that need Docker counted as failed, and two items that only repeat the Fund's template counted as items without evidence |
| 313 | Seven of ten items met | The other three rest on who uses the kit, which a review does not judge |
| 388 | Nothing could be verified | The report links the project's site and no repository, so no code was read |
| 446 | The same gaps in the documents and the proof | It did not say that the project's own Daml build fails |
| 478 | The same reason to send it back, a promised package that is not on npm | Six verdicts were too strict, since the report names no commit |
| 538 | The documents met, the prototype not verified | The reviewers accepted a build. The comment asked for a run on a Canton sandbox, as the milestone says |
| 539 | All five items met, and evidence called incomplete | The project's sandbox script failed, since it ran before anything was built |
| 554 | The same reasons to send it back | |
| 555 | Two major findings, missing proof of the runs on a node, and one of four items met | Both findings are true. One is about a CI run of another commit, though the report also links the run of the delivered commit, which passed. The generator was only `Partly met` because a published package did not build in an empty project, which its item does not ask for. The reviewers ran one live test on a LocalNet themselves |
| 558 | The one item met | The reviewers ran the installer and started a network. The review read the code and the release |
| 789 | Two missing modules and unproved runs | The reviewers sent it back because a newer `dpm` fails on the SDK version that the code pins, which the comment did not say |

## The second round

| Issue | The reviewers | Steps | Covered | In part | Not covered | Lines | Right | Wrong | Not useful |
|---|---|---|---|---|---|---|---|---|---|
| 274 | accepted | 6 | 1 | 4 | 1 | 90 | 85 | 3 | 2 |
| 388 | sent back | 6 | 2 | 1 | 3 | 27 | 23 | 2 | 2 |
| 478 | sent back | 9 | 3 | 4 | 2 | 67 | 64 | 3 | 0 |
| 539 | accepted | 4 | 3 | 1 | 0 | 30 | 27 | 2 | 1 |
| 554 | sent back | 9 | 8 | 0 | 1 | 55 | 46 | 2 | 7 |
| All | | 34 | 17 | 10 | 7 | 269 | 245 | 12 | 12 |

Of the 52 verdicts among these lines 47 were right. 388 ran again after a repair, and the table gives its second run. In all five the evidence check still found something missing that stops a normal review.

The program of this round held the repairs below but those that came from what it showed. These are the lines between two cited lines, the record of pushes, the flow on LocalNet, the earlier version of a package and the rule for every pass to say who did not run a step. The second run of 388 held all of these but the first and the last. A third run, which was not read line by line, held these too. Its verdicts were the same, and each reason that named a missing run said that the review had not made it. The repairs on `--all`, on a test command without a count and on the message of a failed Go test came after these runs, and so did asking YouTube about a video. The program also held changes that were not merged yet. By two of them the Daml SDK that each package pins is installed, and a script of the repository runs after the project's build. Without the first nothing of 539 can be built, and three of its five items are `Can't verify`.

| Issue | What changed for a reader of the comment |
|---|---|
| 274 | Seven of fourteen items are met instead of three. The comment still called one item bare of evidence, since the bot had passed over the line with the link |
| 388 | The code is read. 1,726 of its tests pass and three fail, two of them only because of how the review's own image was built, which the comment does not say. No item is met. The comment says that no mint was run on LocalNet and asks for a log of one, and a normal review would have stopped there. The reviewers sent the milestone back because a mint to another party failed on LocalNet |
| 478 | Five items are met that were not before. The reason to send it back is the same, but the item on the missing package now reads `Partly met` and not `Not met`, since an older version of it is on npm. One item is still lowered because the test file of an example does not compile |
| 539 | The project's script passes all of its 19 tests on a sandbox. A normal review would still stop, since the report links no log of them |
| 554 | The reasons to send it back are the same. One test failed because the review gave it the wrong kind of synchronizer ID |

## What was wrong, and what was changed for it

| What was wrong | Issues | What was changed |
|---|---|---|
| The report named no version, so the bot took the commit that the branch had then. The code there counted as the team's word only, and six items were `Can't verify` for that | 478 | GitHub's check suites are asked for that commit as well, and they show that it was there before the report |
| An item that only repeats the Fund's template, such as "Deliverables completed as specified for each milestone", counted as one without evidence | 221, 274, 539, 789 | It needs no evidence of its own when the milestone lists its deliverables |
| The bot passed over a line with a link between two lines that it cited, and called the item bare of evidence | 274 | The lines between count too |
| A report that links only the project's GitHub Pages site had no delivered repository | 388 | The repository that publishes the site is taken |
| The bot read only the newest hundred entries of GitHub's record of pushes, and took a commit seven weeks older than the report | 388 | The record is read back to the report, up to a thousand entries |
| An item that asks for a flow on LocalNet was met from its code alone | 388 | It needs a run, a log or an update ID that shows the flow there |
| A reason said that a step did not run, and not that it was the review that did not run it | 274, 388 | Each pass is told to say who did not run it |
| Go tests were counted by package | 274 | Each test prints a line and is counted |
| Two tests failed only in the review's own image, whose basic tools were one program that goes by its name | 388 | After these runs each tool was made a program of its own |
| The scripts that `dpm script` runs on a ledger were not counted | 539 | Each is counted from its own line |
| The model asked for runs that need Docker | 789 | It is told that a run has none |
| The page of a video had no words, since a script builds it, and the comment spoke of a login | 274 | A page keeps its title, and YouTube is asked for the title and the channel of a video |
| A milestone without an audit was asked who its auditor is | 446 | Only a named audit asks for one |
| The line on a release named the reviewed commit, which was another version | 789 | It names the repository alone |
| Code could not decide an item of the evidence check that can stop a review, and the comment was silent about it | 274, 313, 388, 538, 539 | The comment lists each such item with what to give |
| A verdict was `Not met` only because the report was silent | 554 | The silence alone gives `Can't verify` |
| Something that a page shows by a script was called missing | 221 | What the report says of such a page was not seen, and is not missing |
| The failed build of an example's test lowered an item that does not ask for it | 478 | A failed part, or a failed test file, counts only for the items that ask for a build, for tests or for that part |
| A limit that the report or a source states was left out of a verdict | 539, 554, 558 | The reason names it |
| What the work has in place of an item was not looked for | 478 | The reason names both |
| An earlier version of a package counted as a part of the promised one | 478 | It is no part of it |
| A script of the repository ran before anything was built | 539 | It runs after the project's build |
| A script found no `dpm`, though the repository holds Daml packages in folders | 313, 446 | It has the Daml SDK that a package pins |
| `dpm build` in the root of a project with several packages stopped, since the SDK that it pins wants `--all` there | 539 | The run takes `--all`, and the review's own run shows it |
| A run ended with exit 0 after its build step had failed, and the comment did not explain it | 478 | The heading of the runs says that the exit is that of the last command that ran |
| A reason said that tests skipped for want of a party, though the run had been given one | 554 | The passes that read the logs see the variables of each run |
| `dpm test` ended with exit 0 and no count, and that read like passed tests | 388 | The line says that no test was counted |
| Only the first line of a failed Go test's message was quoted | 388 | The further lines of the message are quoted too, and the heading says that the test environment does not provide Docker |

## What stays open

- **Steps on a node without a log.** The evidence check asks for a log or a CI run when the report describes such steps, and stops the review without one. Issues 538, 539 and 555 were accepted without it. Question 9 to the committee covers this.
- **Who uses a product.** The review does not judge whether an account belongs to an outside team, so an item on use by others stays `Can't verify`.
- **Live services, devices and scripts of a page.** They stay with the reviewer. The comment names what is missing to check them.
- **Files that the report names.** The bot looks whether each of them is there and does not read them all. On 388 it did not read the one in which a reviewer found why the mint failed, and does not say so.
- **Steps that no run template fits.** A review runs a project's tests, targets, scripts and packages. It does not start `dpm sandbox` and `dpm script` by hand, make a new app from a template or run an installer from a release.
- **Numbers and prices.** The comment gives the number that a milestone asks for and the number found. It does not work out what part of an amount is due.
- **A change against the approved proposal.** On 555 the generator decodes packages in Rust, where the proposal chose a helper on the JVM. The comment quotes both and does not say that they differ.
- **Small finds of a careful reader.** The comment does not tell of compiler warnings or of a mark such as `<<< FILL:` that a template left in the report.
- **The review's own LocalNet.** The comment does not say which version it is. The review gives a run the logical ID of the synchronizer and not the physical one, which some tests of the admin API want. The model is told to leave the variable for that one out.
- **Dependencies of the day.** A build takes the newest dependencies that a project allows, which can be younger than the report.
- **Room in a reason.** A reason is one sentence of at most 200 characters, so for an item with many parts it leaves out gaps or what the work has in their place, as on 478. Question 15 to the committee asks about this.
- **Daml code that needs a step of its own.** 446 and 789 take packages that a script of the project fetches. A run cannot reach the internet, so that code is neither built nor tested. The comment names a DAR that a build lacks and says that the project may fetch it in a step that the review does not run. It does not say when the documents leave out the SDK version that the code pins, which is why 789 was sent back.
