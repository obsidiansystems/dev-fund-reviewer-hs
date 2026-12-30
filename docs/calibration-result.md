# Calibration result

The grant proposal says that the teams will calibrate the bot on the problems that reviewers raised in past milestone reviews. This page says what the bot was run on, what its comments got right and wrong there, and what was changed for it. The rules for this work are in [calibration.md](calibration.md).

The numbers serve to repair the bot. They are no score of it, since most of the milestones were chosen and nobody from outside the two teams graded the comments. The measurement with an outside grader follows [`eval/METHOD.md`](../eval/METHOD.md).

## Milestones that the bot had not seen

The 30 milestones of the next section helped to write the bot's guide, its instructions or its checks, so their figures flatter it. This section shows how the bot did on deliveries that nobody had prepared it for.

These are 27 open milestone issues with a delivery report, on which the bot had never run. Each has a comment of at least 300 characters with a link. A public random number put them in order before anybody had looked at more than their titles, dates, labels and accounts and the lengths of the comments. Issues whose comments hand in no work, such as those of the security reviews, were passed over. The runs came in three rounds of their own, later than the three rounds on twelve other milestones further down this page. The version of the program was settled before the first run of each round, and two sessions of a language model, called the readers here, judged every milestone as the next section describes. After each round some of the faults that it had shown were repaired, by general rules. An item below is a deliverable or an acceptance criterion of a milestone. The two figures of a cell are the shares of the items on which the bot agrees with the first and with the second reader.

| Round | Milestones | Items | First run | This version | The readers with each other |
|---|---|---|---|---|---|
| First | 277, 541, 542, 550, 559, 560, 619, 641, 668, 1051 and 1164 | 51 | 71% and 73% | 82% and 82% | 96% |
| Second | 308, 565, 639, 818, 824, 838, 929, 1049 and 1050 | 71 | 76% and 76% | 87% and 90% | 96% |
| Third | 212, 278, 358, 364, 640, 930 and 1128 | 34 | 59% and 59% | 68% and 68% | 100% |
| All | | 156 | 71% and 71% | 81% and 83% | 97% |

The first run says most about a new delivery whose author the bot can tie to the grant. It agrees with either reader on 71% of all items, and on 59% in the last round, though the bot had been repaired twice by then. The column "This version" holds later runs of the same milestones, after the repairs that the first runs had led to, so it flatters the bot. The reviewers had not decided on these milestones when the bot ran, so this page does not say what the bot or the readers found on any one of them.

### Where the bot and the readers differ

In the first runs the bot gave another mark than both readers on 44 items.

- On 17 it said `Can't verify` or gave no verdict, where both readers held that the bot could have checked the item. Four of them are all the items of one milestone, whose criteria it had not read.
- On 13 it was stricter than both.
- On 9 it gave a verdict where a reader left the item to people or could not check it.
- On 5 it was more lenient than both.

This version differs from both readers on 26 items. On 7 of them it says `Can't verify`, on 6 it is stricter, and on 5 it gives a verdict where a reader left the item to people or could not check it. On the other 8 it is more lenient than both, where the first runs were so on 5. It says `Met` on 4 items where both readers say less. On two of these the missing part came a few minutes after the report, and the bot takes the delivery as it stood on the day of the report.

### What it judges well and where it needs help

Two other sessions sorted each of the 471 items of all 57 milestones by the proof that decides it. They agreed on 438, and the table counts these. Its last column is the mean for the two readers. The runs on the 27 milestones are those of this version. The runs on the 30 are the later ones that the next section names below its table, made with a slightly older version. By then the bot had been written or repaired from all of these milestones, so the shares flatter it.

| What decides the item | Items | The bot agrees with a reader |
|---|---|---|
| A package, a release, a license or a public repository | 28 | 95% |
| Users, partners, feedback or an audit | 56 | 89% |
| A demo, a video, a workshop or an event | 9 | 89% |
| A document, a guide or a specification | 62 | 89% |
| Tests or CI | 12 | 88% |
| A feature, a contract, a program or an integration | 217 | 86% |
| Something that runs or was shown on a network | 24 | 77% |
| Support, maintenance, a timeline, a report to the Fund or the deliverables as a whole | 22 | 68% |
| A measured number, such as speed or uptime | 8 | 50% |

Some things it cannot see at all. When nothing else settles an item, it says `Can't verify` and why, and a person has to look.

- A private repository or a page behind a login.
- A fact on DevNet, TestNet or MainNet that only a Scan shows, since no Scan is set for the bot's jobs. Question 31 to the committee asks for one of MainNet.
- A page that stays empty without a browser.
- Code that lies outside GitHub, a picture or a scanned PDF file. Of a video on YouTube it reads the title, the channel, the day and the description, and it may say `Met` on these alone.

It also reads no report by an account that it cannot tie to the grant. A listed reviewer or the champion links the account with `/verify @login`.

### How these runs were made

They asked the model through Claude Code, like those of the next section. Claude Code counts each call of a tool as a turn, which a review on GitHub does not. So in the third round and in the runs of this version the limits on turns were three times as high as in a review. In the first two rounds they were as high as in a review, which left the bot fewer calls than it has there. So part of the rise from the first run to this version can come from the limits. In the first round Claude Code also cut the description of a tool after 4,096 characters.

A report that its author edited within an hour of posting is taken as of that edit. The first runs on 277, 542 and 559 had read the text before the edit, and the readers had the text after it. The three ran once more with the same program. With these runs the first row would read 73% and 75%.

On some of these milestones the bot does not know by itself that the author of the report belongs to the grant. The runs took the link as made. On 565 the link was missing in the first run, which read no report, and the table counts a second run with the same program. With the first one the second row would read the same.

On 212, 364, 640 and 930 the bot had read code or pages that the readers did not have. Two more readers had these too, and their answers count under "This version". The last column of the table is that of the first readers. With the later ones it would read 97% in the third row and 96% in the last.

## The verdicts beside those of two model readers

The rounds further down this page hold each line of a comment against its sources. They do not show how often a verdict is the one that a grader would give. For that, each of 30 milestones was given to two sessions of a language model, called the readers here. They judged all its items by [`eval/GRADER.md`](../eval/GRADER.md), without the bot's comment and without each other's answers. These figures are not the 85% of Milestone 1, which counts the lines of whole comments as a grader from outside both teams judges them.

| Milestones | Items | The program before | The new one, first count | The new one now | The readers with each other |
|---|---|---|---|---|---|
| 276, 356, 463, 552, 553 and 823 | 70 | 57% and 60% | 76% and 80% | 84% and 89% | 96% |
| 244, 273, 281, 287 and 312 | 33 | 52% and 48% | 76% and 73% | 91% and 88% | 97% |
| 219, 220, 272, 286, 311, 476 and 638 | 109 | 60% and 61% | 72% and 69%, with an earlier draft | 90% and 88% | 93% |
| 221, 274, 313, 388, 446, 478, 538, 539, 554, 555, 558 and 789 | 103 | 60% and 62% | used to write the instructions | 91% and 93% | 92% |

The first figure of a cell is the share of items on which the bot agrees with the first reader, and the second figure is that for the second reader. The rule is in section 7 of [`eval/METHOD.md`](../eval/METHOD.md). The last column is the share on which the two readers gave the same marks. The new program reads more pages, has other instructions and judges with Claude Opus 5.6 where the one before used Claude Opus 5.5.

### What the figures say

In this table the first count in the first row says most about a milestone that the bot has not seen. Until then neither the instructions in `prompts/` nor the guide in [`knowledge/`](../knowledge/README.md) had been written from these six milestones, though some of the gates and code checks had. The guide was written from all five of the second row and from 16 of the 19 in the last two rows. The instructions were written from what the last two rows showed, and after the first count they were changed for the first two rows as well. So the figures under "The new one now" flatter the bot in every row.

The runs of the table were made before those of the section above, so "The new one now" is not the version that the section above calls "This version". After the repairs from the first two rounds of that section, all 30 ran once more. On the 315 items the bot then agreed with the readers in 88% and 89%, where the runs of the table agree in 89% and 90%. On three items it said `Met` where both readers said less. On two of these, both on 554, it had the output of later runs of its own on a LocalNet, which the readers did not have.

The program before was mostly too careful. It left 121 of the 315 items at `Can't verify`, and the new one leaves 26. The third round below calls 94 of the 102 verdicts of the same runs on the twelve right. There a `Can't verify` is right when the reason it gives is true. Here it agrees only where the reader says that the bot could not have checked the item.

The counts in this paragraph leave out the items that the bot or a reader left at `Can't verify`. On seven items the program before was more lenient than both readers, each time with `Met` where they said `Partly met`. The new one is so on two, both on 553, with `Partly met` where they said `Not met`. Each of the two was stricter than both readers on six items. In the first count of the first two rows the new one was more lenient on six items, three on 553 and three on 287. The reviewers had accepted 553 and sent 287 back. On 287 it had counted an app that the team had withdrawn before the report, and a test offered as the demo that still failed when the report was written.

### What the readers had

They had the issue up to the delivery comment, the proposal and the pages that the report links, as far as these could be saved. On the 11 milestones of the first two rows and on 219, 220 and 286 they also had the other pages that the bot had opened, and no page beyond those. For the first two rows these are the pages of the run of the first count, so a page that the bot missed there was missing for the readers too. On the 20 milestones where the bot had found a delivered repository, they had its code at the delivered commit, its releases, its CI runs and the output of the review's own runs. On 554 they had an earlier text of `eval/GRADER.md` and the reviewers' later comments too.

On 219, 220 and 286 a first pair of readers had only the pages that the report links. They left 10 of the 17 items of 220 and all 7 of 286 at `Can't verify`. A second pair had the pages that runs of the bot had opened as well, and its answers count here. With those of the first pair the third row would read 67% and 70% for the program before, and 83% and 84% for the new one now. The new one would then also read `Met` on five items of 286 that both readers had left at `Can't verify`.

One reader wrote that its session began with notes on this project, with figures of agreement and no verdict on its milestone. On 220, 221, 273, 281, 286 and 312 a saved page or the evidence checklist told a reader something of the later review or of what the report gave or lacked. On 312 the page was a reviewer's own assessment of the milestone. All of them wrote that they took no mark from it. The bot itself opened that assessment, which also covers 311, in its counted runs on 311 and 312. On 312 its run under "The new one now" cites the reviewer's words for two verdicts. On a new delivery there is no such page yet, and a run as of a past day now leaves out an issue or a pull request that was opened later.

The readers are sessions of the model that the bot itself uses now. So they may agree with it more often than a person would, and more often than with the program before, which used another model.

### How the runs were made

In the last row the runs of the program before are those in the table of the third round below. All the other runs asked the model through Claude Code in place of its API, with the same instructions and tools. The limits on the cost and the tokens of a review did not act in them. In the runs under "The new one now" and in the later runs of all 30 the limits on turns were higher than in a review too. On 272 an earlier draft of the new program gave the same six verdicts both ways. Claude Code cut the description of a tool after 4,096 characters in these runs, so the bot did not see the end of it, which says how a run on LocalNet gets its settings. Each figure comes from one run of each milestone, and two runs of the program before on 476 and on 638 each differed in three verdicts.

The first count in the third row is that of an earlier draft of the instructions, before they were changed for these seven. Its first run on 476 left 36 of the 42 verdicts without their second check, since the test bench had cut long answers short, and the run after it is counted. The runs on 286, 287, 388 and 552 under "The new one now" were made just before the instructions got their clause on PDF files.

On 244, 281, 552 and 553 the program before found no delivery report, since the comment of the team there is only a few lines with links. The new one reads such comments when a person starts the review.

On eight of the 30 milestones the bot did not know by itself that the author of the report belongs to the grant, and then it reads no report. The runs took the link as made, but for those of the program before on 244 and 281. On 281, 287, 538, 539 and 823 a listed reviewer can make it with `/verify`. On 552 and 553 the author is a listed reviewer too, whose organization stands in the Fund's directory by its initials alone. The bot did not take initials for a name when these runs were made, so `grantees.yml` had to name the account or its organization. It takes them now, so it knows this author by itself. On 244 the author is a listed reviewer too, and the title gives the number of the proposal without a `#`. The bot did not read such a number when these runs were made, so it had no way. It reads it now, so `grantees.yml` can name the account there as well. Without the link the six items of 244 would stay at `Can't verify`, and the last figures of the second row would be 76% and 73%.

The new program had run on 244, 281 and 287 before, without the link. It read no report and left all 14 items at `Can't verify`. The first count leaves those three runs out. With them it would be 55% and 52% in the second row.

Three more milestones, 215, 246 and 307, ran with the program before alone and are not counted. The runs and the readers' answers are not in this repository. The measurement with an outside grader is still to come. 276, 356, 463, 555 and 823 are listed as candidates for it in [`eval/exclusions.json`](../eval/exclusions.json), and the instructions have now been written from them or changed for them.

## What was run

Twelve past milestones of other grants are set aside for this, the category `backtest` of [`eval/exclusions.json`](../eval/exclusions.json). None of them can be held out. The ledger also records that one of the two teams is named as a user of 221, 274, 313 or 388, or posted feedback on it. The Fund's reviewers accepted seven of them and sent five back.

Each review ran with the model and the test environment, in the mode `measure`. That mode posts nothing and goes on where a normal review stops for missing evidence. The gates were left out, since they read the issue as it is now. Each review read the issue as it stood at the first delivery comment, so it could not see what the reviewers wrote later. The pages that a report links were read as they were on the day of the run.

The first round covered all twelve. The second round ran five of them again with the repairs. On 388 it showed that the bot had read a commit seven weeks older than the report, so that was repaired too and 388 ran twice more. The third round ran all twelve. After the repairs that came from it, 221, 274, 313, 388, 446 and 539 ran again. The new comments asked for more repairs, so 221, 274 and 446 ran once more, and at last 221 alone. The table of this round gives the last run of each issue. The comments on the other six were written without most of these repairs.

## How the comments were read

A session of a language model held each comment against the issue, the code and pages that the review had recorded, the logs of its runs and what the reviewers had written. A second session saw these judgements. It judged again each verdict, each finding, each line called wrong or not useful and at least one in three of the others, and its word stands. In the last runs on 221, 274 and 446 a line that had not changed kept its earlier judgement.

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
| 313 | Seven of ten items met | The other three rest on who uses the kit, which the review did not judge then |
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

## The third round

| Issue | The reviewers | Steps | Covered | In part | Not covered | Lines | Right | Wrong | Not useful |
|---|---|---|---|---|---|---|---|---|---|
| 221 | accepted | 5 | 0 | 5 | 0 | 47 | 44 | 2 | 1 |
| 274 | accepted | 6 | 0 | 5 | 1 | 88 | 87 | 1 | 0 |
| 313 | accepted | 6 | 2 | 1 | 3 | 35 | 33 | 2 | 0 |
| 388 | sent back | 6 | 2 | 1 | 3 | 28 | 27 | 0 | 1 |
| 446 | sent back | 19 | 5 | 3 | 11 | 25 | 23 | 2 | 0 |
| 478 | sent back | 9 | 3 | 4 | 2 | 67 | 65 | 2 | 0 |
| 538 | accepted | 4 | 3 | 0 | 1 | 31 | 29 | 1 | 1 |
| 539 | accepted | 4 | 4 | 0 | 0 | 26 | 26 | 0 | 0 |
| 554 | sent back | 9 | 8 | 0 | 1 | 53 | 46 | 1 | 6 |
| 555 | accepted | 5 | 2 | 1 | 2 | 59 | 55 | 2 | 2 |
| 558 | accepted | 4 | 2 | 0 | 2 | 34 | 32 | 0 | 2 |
| 789 | sent back | 4 | 0 | 2 | 2 | 31 | 29 | 1 | 1 |
| All | | 81 | 31 | 22 | 28 | 524 | 496 | 14 | 14 |

Of the 102 verdicts among these lines 94 were right and 8 were wrong. Two of the wrong ones, both on 478, read `Met` and `Can't verify` where `Partly met` was right. In the other six only a part of the reason was wrong. Of the 28 steps that were not covered, 11 came after the first delivery comment and 4 need a live service or a person. The other 13 are gaps of the bot. It missed 7 of them, and 6 are things that it does not do.

In nine of the twelve the evidence check found something missing that stops a normal review. The reviewers accepted four of these, 221, 538, 539 and 555.

| Issue | What changed for a reader of the comment |
|---|---|
| 221 | No item is met in full, as before. Five read `Partly met` for parts that the report itself calls missing or different, such as holder distribution and the calls a minute of the free tier. The others read `Can't verify`, each with its cause, such as an API key or a phone. The item on the SDK no longer reads `Not met`, and its reason says that npm lists no such package |
| 274 | Five of fourteen items are met, where the second round had seven. The comment names what falls short of the words of three items. One of the listed examples uses generated types where two are asked for, the upgrade playbook has no step for a new Daml-LF version, and the report itself says that the dApp client does not follow the current CIP-0103. For the first two `Met` could be defended too. On the third the comment leaves out that the report puts this work outside the grant |
| 313 | Seven of ten items are met, as in the first round. The reason on an outside adapter says that its page shows less than the report names, which is not so, and another reason does not say that it was the review that ran nothing on TestNet |
| 388 | The items on `token create`, `token mint` and `token transfer` read `Can't verify`, and each reason says that the review did not run the command on LocalNet. The two tests that had failed because of the review's own image pass now. One test still fails, most likely because the run has no Docker, and the reasons that name this test do not say so |
| 446 | The comment says that `withdraw` and `cancel` refuse by default the streams that `create` makes, that the review's own Daml build lacked a file and which script fetches it, and that the integration guide reads a field that `createStream` does not return |
| 478 | The missing package reads `Not met` again, since an earlier version is no part of it, and a type error in a test file no longer lowers the item on monitoring adapters. It still counts against the item on bundle size, which reads `Can't verify` though the review's own run of the size check passed. The item on log events reads `Met`, though two others say that one of the phases has no event |
| 538 | The ask for documents on a site is taken back, with its sources. The comment names the two steps of the prototype that the review did not run |
| 539 | All five items are met, by runs in memory and on a sandbox. A normal review would still stop, since the report links no log of the project's script |
| 554 | The comment names a gap in the WebSocket client. It also says that errors there never retry, which is not so. The test that had failed because of the review's own synchronizer ID passes, since the run no longer gets that ID |
| 555 | One of the four items is met, as in the first round, though the reviewers accepted the milestone. The comment says that the generator decodes packages with its own Rust code, and not with the library that the item names. It does not say that a document of the project calls this a departure from the proposal, to be raised with the committee |
| 558 | The comment names the version of Splice that the release pins, and says that GitHub names no license for the repository |
| 789 | The tool and the libraries are met, since the modules that the proposal calls optional no longer count against them. The comment says that the Daml code was neither built nor tested. It also says that both repositories hold the `dpm` steps and the composition of modules, and only one of them does |

## What was wrong, and what was changed for it

| What was wrong | Issues | What was changed |
|---|---|---|
| The report named no version, so the bot took the commit that the branch had then. The code there counted as the team's word only, and six items were `Can't verify` for that | 478 | GitHub's check suites are asked for that commit as well, and they show that it was there before the report |
| An item that only repeats the Fund's template, such as "Deliverables completed as specified for each milestone", counted as one without evidence | 221, 274, 539, 789 | It needs no evidence of its own when the milestone lists its deliverables |
| The bot passed over a line with a link between two lines that it cited, and called the item bare of evidence | 274 | The lines between count too |
| A report that links only the project's GitHub Pages site had no delivered repository | 388 | The repository that publishes the site is taken |
| The bot read only the newest hundred entries of GitHub's record of pushes, and took a commit seven weeks older than the report | 388 | The record is read back to the report, up to a thousand entries |
| An item that asks for a flow on LocalNet was met from its code alone | 388 | It needed a run, a log or an update ID that shows the flow there. Since the last round an item needs such proof when it asks that something happened, works or passes, and a command is judged by its code |
| A reason said that a step did not run, and not that it was the review that did not run it | 274, 388 | Each pass is told to say who did not run it |
| Go tests were counted by package | 274 | Each test prints a line and is counted |
| Two tests failed only in the review's own image, whose basic tools were one program that goes by its name | 388 | After these runs each tool was made a program of its own |
| The scripts that `dpm script` runs on a ledger were not counted | 539 | Each is counted from its own line |
| The model asked for runs that need Docker | 789 | It is told that a run has none |
| The page of a video had no words, since a script builds it, and the comment spoke of a login | 274 | A page keeps its title, and YouTube is asked for the title and the channel of a video |
| A milestone without an audit was asked who its auditor is | 446 | Only a named audit asks for one |
| The line on a release named the reviewed commit, which was another version | 789 | It names the repository alone |
| Code could not decide an item of the evidence check that can stop a review, and the comment was silent about it | 274, 313, 388, 538, 539 | The comment lists each such item with what to give |
| A verdict was `Not met` only because the report was silent | 554 | The silence alone gave `Can't verify`. Since the last round the bot looks where the item would stand, and what it does not find there is missing |
| Something that a page shows by a script was called missing | 221 | What the report says of such a page was not seen, and is not missing. Since the last round it is missing when the text of the page gives what stands beside it and not even its name |
| The failed build of an example's test lowered an item that does not ask for it | 478 | A failed part, or a failed test file, counts only for the items that ask for a build, for tests or for that part |
| A limit that the report or a source states was left out of a verdict | 539, 554, 558 | The reason names it |
| What the work has in place of an item was not looked for | 478 | The reason names both |
| An earlier version of a package counted as a part of the promised one | 478 | It was no part of it. Since the last round an earlier form of what the item asks for is some of it |
| A script of the repository ran before anything was built | 539 | It runs after the project's build |
| A script found no `dpm`, though the repository holds Daml packages in folders | 313, 446 | It has the Daml SDK that a package pins |
| `dpm build` in the root of a project with several packages stopped, since the SDK that it pins wants `--all` there | 539 | The run takes `--all`, and the review's own run shows it |
| A run ended with exit 0 after its build step had failed, and the comment did not explain it | 478 | The heading of the runs says that the exit is that of the last command that ran |
| A reason said that tests skipped for want of a party, though the run had been given one | 554 | The passes that read the logs see the variables of each run |
| `dpm test` ended with exit 0 and no count, and that read like passed tests | 388 | The line says that no test was counted |
| Only the first line of a failed Go test's message was quoted | 388 | The further lines of the message are quoted too, and the heading says that the test environment does not provide Docker |
| An item that asks for a command was met from the command's code, though no run showed what it does on a ledger | 388 | The rule on flows named such a command too. Since the last round the command is judged by its code again, followed up to the request that it sends, and the reason says what the review did not run |
| A verdict was raised to `Met` because the items beside it were met | 388 | The last pass is told that this is no ground for it |
| A fact lowered two items and left a third one that cites the same claim | 478 | The answer to a changed verdict names the other items that cite it |
| A reason said that no Daml build ran, though the review's own build had run and failed | 446 | Each pass is told that a run that failed did run |
| A reason said that a page shows no date, though only the title and the channel of its video had been read | 274 | It says that the review did not see it, and the line on a link to a recording says that too |
| A reason took the teams of the report for apps | 274 | The first pass is told to say when a source counts something else than the item. The last run on 274 did so in one of two reasons |
| A reason passed over a guide that the code contradicts | 274, 446 | It says where the two disagree |
| A reason said `never`, `no`, `only` or `both` where its claims showed less | 221, 446, 554, 789 | Such a word needs claims that show each case |
| `A private repository` was given as the cause, though the report names no repository | 221 | The words are `no repository that the review can read` |
| A reason blamed a missing repository, though a key would have shown the item | 221 | The bot is told when each of the two causes fits |
| A reason was lost at the final check, since a quote held the time at which the page was read | 221 | The first and the last pass are told to quote no words that change with each read |
| The last pass lowered six verdicts because the pages were read after the report | 221 | What a web page shows counts as there on the day of the report, unless a source dates it later |
| The bot had found no such package on npm, and no claim could say so | 221 | The claim on a version of a package can say that the registry lists none |
| An example did not count since the report calls it reworked | 274 | What was there before the grant counts too, unless the item asks to add or to change it, and the reason says so |
| An open question was shown as a heads-up | 274 | What the review could not read or run is `Can't verify` |
| A linked CI run of a merged pull request was a major finding, though the linked run of the delivered commit had passed | 555 | It is left to a person |
| A reason said that a published crate failed to build, though Cargo had left it out since it holds no library | 555 | The run names such a crate, and the target of a crate that did not compile |
| The comment did not say what is unclear in an item that code could not decide, nor which asks the model had dropped | 274, 313, 388, 446, 538, 789 | It says both, the dropped asks with their sources |
| The report links a page as the proof of an item, and the evidence check still asked for it | 221 | The evidence check is told that the line with that link counts. The last run on 221 did not follow this |
| The line on the project's CI named the two checks of thirty that failed and none of the others, and a commit taken by guess did not name its branch | 388, 539 | The line also names up to eight of the others, and the head of the comment names the branch |
| The comment said that the review cannot tell whether a link goes to a branch or to a tag, though its own head names the branch | 538 | The line says that the link may go to a branch, and that a branch can change |
| The codes that colour a terminal took up room in the quote of a test log, which then held under 1,000 characters | 446, 478 | The codes go before the quote is cut to 1,500 |

## What stays open

- **Steps on a node without a log.** The evidence check asks for proof that such steps ran, such as a log, a CI run or update IDs, when the criteria name them, and stops the review without it. Issues 538, 539 and 555 were accepted without it. Question 9 to the committee covers this.
- **Who uses a product.** The review does not judge whether an account belongs to an outside team. Since the last round an item on use by a named project or team is judged all the same, by that party's own repository, pull requests and pages and by the comments that other accounts posted before the report, each at its word, and the reason says that the review did not check who owns the account. A comment alone supports no `Met`. Numbers of users stay `Can't verify`, unless the report's own number is below the one asked for.
- **Live services, devices and scripts of a page.** Since the last round the page of a live service can show that it is there. How it behaves, what needs a device and what a page shows by a script stay with the reviewer, and the comment names what is missing to check them.
- **Pages of the team.** In these rounds a page that the team controls was only the team's word, and that alone supported no `Met`. On 221 the reviewers opened two such pages and accepted the milestone, while no item that rests on such a page could read `Met` in the comment. Since the last round the model can cite a page that is itself what an item asks for as words that the bot read there on the day of the review (`DELIVERED_PAGE`), and that can support `Met`.
- **Files that the report names.** The bot looks whether each of them is there and does not read them all. On 388 it did not read the one in which a reviewer found why the mint failed, and does not say so.
- **Steps that no run template fits.** A review runs a project's tests, targets, scripts and packages, and since the third round also the scripts of a Daml package on a Canton sandbox. It does not make a new app from a template or run an installer from a release.
- **Numbers and prices.** The comment gives the number that a milestone asks for and the number found. It does not work out what part of an amount is due.
- **Asks that the model drops.** The comment lists each with one sentence on why and with its sources. On 446 it dropped two that reviewers made later, on hosted documents and on the security review.
- **A proof on the line of another item.** On 221 the evidence check says that the report gives only a statement for the API tiers, though the report says on the line of the documentation page that this page holds them.
- **The project's own CI.** When a run of the review fails, the comment does not say beside it how the project's CI ended at the same commit, as on 478 and 555.
- **Crates that hold a program.** Cargo leaves such a published crate out of a build. The comment names it, and the review does not install it.
- **Small finds of a careful reader.** The comment does not tell of compiler warnings.
- **The review's own LocalNet.** The comment does not say which version it is. The review gives a run the logical ID of the synchronizer and not the physical one, which some tests of the admin API want. The model is told to leave the variable for that one out.
- **Dependencies of the day.** A build takes the newest dependencies that a project allows, which can be younger than the report.
- **Room in a reason.** A reason is one sentence of at most 200 characters, so for an item with many parts it leaves out gaps or what the work has in their place, as on 478. Question 15 to the committee asks about this.
- **Daml code that needs a step of its own.** 446 and 789 take packages that a script of the project fetches. A run cannot reach the internet, so that code is neither built nor tested. The comment says so. On 446 its reason names the script, and on 789 only the sources do.
- **The version of `dpm` that a user has.** The reviewers sent 789 back because a newer `dpm` fails on the SDK version that the code pins, and no document named that version. The review installs that version, so it does not meet the failure. The comment does not say that the documents leave it out.
