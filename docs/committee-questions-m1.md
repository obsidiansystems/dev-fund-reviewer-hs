# Questions for committee members and Foundation reviewers

Answers are recorded in [requirements-m1.md](requirements-m1.md), each with a link. Each question states what this version of the bot does today, so a short "yes" or a correction is enough. Most of the questions are from FTP's prototype. Their defaults have been checked against this code and corrected where it differs.

## Gates

1. **Champion's endorsement.** No label or field records it. Default (`Gates.Champion.decide`, first rule that applies): the gate passes when the champion moved the item into an endorsed column (Ready for Vote or later), or when the champion commented after the delivery report was posted or last edited, with more than a command such as `/verify`. The gate does not judge what that comment says, so an objection passes it too. It flags an item that reached those columns through someone else's move, and an item with no sign of the champion. The result is unknown when no champion is known or there is no delivery report. A board move counts even if it came before the report's last edit, but a comment must come after it. Should a move made before the report's last edit count? If endorsement should be a label or a command instead, which one?
2. **Unmerged dependencies.** Default (`config/gates.yml`, `Gates.Deps`): the gate flags an unmerged proposal PR; any open PR that changes the proposal's file; a prior milestone that the milestone's section of the proposal or its issue names and that shows no sign of acceptance (an accepted label, or closed); an open GitHub "blocked by" link; and an unmerged PR that the criteria, or the report's lines about merging, depend on, but for a closed one when only the report has such lines and each of them calls it closed. The prototype flagged only open PRs that change this milestone's section; this version flags any open PR that changes the file. Anything to add or drop, and is the wider amendment rule acceptable?
3. **Open vote.** Default (`Gates.Vote`): the gate reads the vote app's comments and labels. It flags an open vote, a last vote that failed, a vote opened before the delivery report was posted or last edited, an open label on the proposal PR, and labels that disagree with the vote app's comments. It changes nothing on the board. Should an open vote change anything else?

## Board

4. **Targets.** Default (`config/board.json`): the bot sets Ready for evidence when evidence is missing and Ready for Milestone Review when a review is posted. It changes the Status only when it is empty, In Progress or one of those two. It never sets In Progress, and never moves an item into or out of Ready for Vote, Milestone Approved, Payment under way or Done. Agreed?
5. **Human moves.** Default (`Board.decideStatus`): when a person moved the item after the bot's last write, the bot leaves it alone until the report changes again. If a person set Ready for evidence and the team then fixed the report, the bot may move the item to Ready for Milestone Review. Agreed?
6. **Failed gates.** Default: a gate reports and never stops a review or holds the board. Should a failed gate hold the item at Ready for evidence instead?
7. **Not met.** Default: a "Not met" verdict never changes the board. People decide. Agreed?
8. **Items missing from the board.** Default (`Write.Main.writeBoard`): the bot posts its review and does not add the item. The run then shows as failed in the Actions tab and says why. On the issue only the gate on the champion's endorsement says so, when it knows the champion and no comment of theirs lets it pass. Agreed?

## Evidence and stops

9. **Stops.** Default (`criteria/evidence-checklist.json`, `Evidence.Decide`): the review stops, with a list of what is missing, only when a checklist item is missing whose `blocks` condition holds for this milestone. Examples: no delivered version; no evidence for an acceptance criterion; or a promised package version, deployed address, run on a node, audit report or adopter confirmation that is not there. A criterion that only says how the Fund decides, or only asks for the deliverables that the milestone lists, needs no evidence of its own, and an item asked only for criteria whose evidence went to the committee or is offered on request is Can't verify; neither stops the review. Every other gap is listed without stopping the review, and a `/verify` by a listed reviewer or the champion goes past the stop. In the last dry runs on twelve past milestones ([calibration-result.md](calibration-result.md)) nine would have stopped, and the reviewers had accepted four of the nine. Is that the right line?
10. **The evidence checklist.** It was built from reviewer comments on past milestones. Are there things you always ask for that it should include?

## People and tags

11. **Listed reviewers.** The proposal names SIG members and Foundation and Digital Asset staff, listed in the Fund's `reviewers.yml`. Default (`fund/reviewers.example.yml`): the draft of that list also holds the committee's binding voters and alternates, in a SIG or not. Agreed, and is anyone missing?
12. **Tagging list.** Default (`Post.Policy.chooseTags`): the bot tags the milestone's champion, plus people from `tagging.yml` for the proposal's area or the criterion's topic, at most `max_tags` (three) in all, and only for a criterion with a heads-up. One that is Can't verify tags nobody. Who should be on the list for each area?
13. **Grantee.** Default (`Grantees`): the grantee set is the merged proposal PR's author and commit authors, the people `grantees.yml` lists for the grant, and any account that a listed reviewer or the milestone's champion links with `/verify @login` and whose report on the issue the review would then read. While the grantee set has no report there, a comment with a link or a picture is enough. A listed reviewer from the grant's own organization counts as a grantee, not as a reviewer. Unlike in the prototype, a report author who committed to a linked repository is not a grantee unless a listed reviewer or the milestone's champion links them. Is anyone else a grantee for the purpose of the run limit?

## Verdicts and the report

14. **Heads-ups.** Default: criteria that need a quality judgement (design quality, how clear or complete documentation is, ease of use) get a heads-up that says what the bot checked and found, not a verdict. Which other kinds of criteria should get a heads-up?
15. **Format.** The report is one comment per milestone, with one line per criterion, a reason of at most 200 characters on each, and, instead of an overall label, a table on top that lists the criteria under each verdict and gives the first words of each that is not Met. What do you read first? Is anything missing or too long?

## Runs and limits

16. **Run limit.** Default (`config/limits.json`): the grantee gets three runs a day per milestone issue, report edits included. Listed reviewers have no limit of their own. All reviews together, whoever starts them, are at most 30 a day (`reviewsPerDay`), and a `/verify` over that has to be repeated the next day. Are three and 30 right?
17. **Time.** Default: a review may take up to two hours, of which builds and tests may take one hour, at most 15 minutes a step. Is that acceptable for a review posted on the issue?

## Measurement

18. **Held-out eval.** After leaving out both teams' milestones and the ones the bot's notes use, very few closed milestones that were sent back remain. Default (`eval/METHOD.md`, `Eval.Draw`): hold out every eligible sent-back milestone, up to ten, and fill the twenty with accepted ones. Agreed? Of the milestones listed on 28 October 2026, one sent-back and 15 accepted ones are eligible, so twenty cannot be drawn yet, and until there is a draw no Milestone 1 measurement counts as enough (`Eval.Composition`). The sent-back one is eligible only under the exception that section 2 of `eval/METHOD.md` proposes, that what a team member reads as a voting member of the committee does not exclude a milestone. Is that exception agreed? Should the draw wait for more closed milestones, or hold out fewer?
19. **Grader.** Who grades the Milestone 1 measurement? The grader records their own verdict on a blind sheet before seeing the bot's lines (`Eval.Sheet`, `Eval.Sheet.Reveal`). The proposal asks for at least 85% of evidence checks and verdicts correct. Default (`Eval.Score.M1`): the share is taken over the verdicts, heads-ups, evidence items, gates and code checks of the bot's comment. A line that the grader calls true but not useful counts as correct. A verdict or a heads-up must also agree with the blind sheet, and a criterion with neither counts as a wrong line. `dfreview eval score` also prints the share of the verdicts alone and that of the other lines alone. Should the verdicts reach 85% on their own? Should a line that is not useful count as correct?

## AI policy and installation

20. **AI policy.** The Fund's AI policy asks people not to post AI-generated feedback they have not read. How does it apply to the bot's own account, given that every report says it is automated output and that reviewers remain responsible?
21. **The App.** Foundation staff own the installation and the GitHub App. Who creates it, and who holds the key?

## The Milestone 3 share

22. **What counts.** A Milestone 3 report needs listed reviewers to mark fewer than 20% of its verdicts and findings wrong. Default (`Marks.summarize`): marks are counted per kind of line (verdicts, heads-ups, gates, evidence items, code checks, runs), once per line however many reviewers marked it, and only marks by listed reviewers who are neither team staff nor grantees count. Gates, evidence items and runs are neither verdicts nor findings. Should heads-ups count toward the share?
23. **A report with nothing to mark.** A report that stopped at the evidence check while every code check passed has no verdict and no failed finding. Should such a report count toward Milestone 3?

## Monthly limits

24. **Monthly limits.** Default (`docs/design.md`, section 7): a month above 35 reviews, 420 builds or USD 525 of model spend triggers a re-scope with the committee. Are these numbers right? `dfreview costs` adds a month up from the manifests of its runs, with measurement runs on a line of their own, outside the totals. Should measurement runs and eval reruns count?

## Milestone issues opened by hand

25. **The proposal PR an issue names.** For Foundation reviewers. When a milestone issue names a proposal PR, the bot reads the criteria from the milestone's section of that PR's merged proposal, found by the milestone's number and name in the issue's title (`Spec.loadSpec`). An issue opened by hand can name another grant's PR whose proposal has a milestone with the same number. Default: the number alone is enough. Should the bot also require a name to match, and if so, the milestone's name or the grant's?

## Example runs

26. **An example that exits 0.** The bot can build and test the delivered code in the test environment, and run an example of it: a binary or example of a Rust crate, an sbt task, a make target, a script of the repository or a script of `package.json` (`Sandbox.Templates`). Default: only a build that passes, or a test run that passes with at least one test counted, is a fact that can support Met (`Verify.Claims.Runs`). An example that runs and exits 0 is only supporting evidence, and an item that asks for one is judged by the files that it runs. Should such a run be enough for Met? If so, only when the bot also confirms what it did on that run's LocalNet?

## Staff notes

27. **Foundation staff without reviewers.yml.** The vote gate reads only the vote app's comments and labels. It does not read notes that Foundation staff post after a vote opens, such as a payment note. Should it, once `reviewers.yml` lists Foundation staff?

## Reports that a reviewer posts

28. **A report that a listed reviewer posts.** The proposal says that a review starts when the grantee or a listed reviewer posts or edits a delivery report. Default (`Trigger.Decision.reportChange`): a listed reviewer's edit of the grantee's report starts one. A report that a listed reviewer posts starts none and is not read as the delivery, since its words do not tell it from a reviewer's remark on the evidence with a link. A reviewer from the grantee's own organization, or one that `grantees.yml` lists for the grant, counts as a grantee, so their report is read. Is that enough? If not, which first line should mark a report that a reviewer posts for the grantee?

## Verdicts that the second pass changes

29. **A verdict that the second pass changes.** The proposal says that a second pass tries to disprove each verdict, and that one it cannot confirm becomes Can't verify. Default (`Agent.State.reviseVerdict`): the second pass confirms a verdict or puts its own in its place, and no further pass tries to disprove that one. In the last dry runs on twelve past milestones it replaced 32 of 102, most of them with the same verdict and another reason. Should a verdict that it changes be Can't verify instead?

## Monthly reports

30. **Monthly maintenance reports.** The proposal says that the bot runs on every new delivery report. Default (`Kind.isMilestoneIssue`): a report starts a review on an issue that has the label `milestone-tracking` or names a milestone in its title. The monthly reports of the maintenance grants have neither, so only a listed reviewer or the champion can start one there. They are 28 of the 109 past deliveries in `eval/labels.json`. Should they start a review too?

## Facts on the chain

31. **A Scan that the jobs can reach.** Delivery reports cite update IDs on MainNet. Default (`DFREVIEW_SCAN_URL`, not set): without the address of a Scan, the bot reports each of these IDs as not verified, and an item that rests on one is Can't verify. The Scan of MainNet that we tried answers only addresses that its operator has let in, and the machines of GitHub Actions share addresses that change. Can the Foundation name a Scan of MainNet that the bot's jobs may call?
