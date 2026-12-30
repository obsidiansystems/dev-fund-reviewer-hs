# Parsing rules for delivery collection — overview

**Purpose.** The delivery-collection sub-step turns the raw GitHub data already
in hand into the delivery picture: which comments constitute the grantee's
report (§§ 2–3), what repositories and links it names (§§ 4, 6–8), and when
the delivered work was submitted (§ 5). This picture drives every downstream
step that must decide what the grantee did and when they did it.

**Input.** All the data needed is already in memory from the gates sub-step —
the milestone issue, its pre-cutoff comments, and the accepted proposal. No
further GitHub reads happen here. The grantee set that filters whose activity
counts is derived first (§ 1) and used by every step that follows.

**Output and how it is used.**

| Piece of output | Used by |
|---|---|
| Delivery report comments (§§ 2–3) | Gates step (acceptance decision) and reviewer display |
| Short comments read in place of a missing report (§ 2) | Checks step and reviewer display — never the gates |
| Later comments by the report author (§ 9) | Reviewer display, in case the report was revised |
| Earlier comments by the grantee and by other accounts (§ 9) | The model, which may find there what an item asks for |
| Accounts not linked to the grant that posted a report or a link (§§ 2, 10) | The comment, which names them and says how to link them |
| Grantee comments with neither a link nor a picture (§ 10) | The comment, which counts them when no report was read |
| Repositories the report links (§§ 6–8) | Checks step resolves commits from these |
| Delivery timestamp (§ 5) | Checks step deadline: commits after this time do not count |
| Links extracted from the report (§ 4) | Identifying the repositories and verifying evidence |
| Full report text joined in one place (§§ 2–3) | Gates step and any step that needs to read the statement whole |
| "No delivery report" note (§ 10) | Surfaced to reviewers so the absence is visible |

**Steps.** The bot works through ten steps in order: identifying the grantee
set, finding which comments hold the delivery report, recognising what a
delivery report looks like, collecting links from the report, setting the
delivery timestamp, identifying the repositories the report delivers, excluding
upstream-organization repositories, capping the repository list, tracking
follow-up comments, and noting when no report was found.

---

## 1  Identifying the grantee set

**Purpose:** Every subsequent step uses the grantee list to decide whether a
comment author is part of the team that submitted the grant. Only grantee
activity can be a delivery report or a later follow-up. The list is compared
case-insensitively throughout.

The grantee logins are lowercased once and held as a set. Any login looked up
against the set is also lowercased before the comparison.

**Complete login examples:**

| Situation | In set? |
|---|---|
| Exact match (`acme`) | Yes |
| Mixed-case match (`ACME`, `Alice`) | Yes — lowercased before comparison |
| Different login (`bob`) | No |
| Prefix-only match (`acme-bot`) | No |

---

## 2  Finding the delivery report

**Purpose:** A delivery report is the grantee's authoritative statement that
work was completed, with links to the evidence. The bot needs to identify
which part of the issue holds the report before it can read links or set a
timestamp. The issue body is preferred over comments: a grantee who opens
the issue often writes the report directly in the body.

If the issue body was written by a grantee and reads as a report (see
section 3), it is the report and no comments are considered. Otherwise the
bot collects all comments that individually read as reports, in chronological
order. All report-like comments by the grantee are kept, not just the last,
because a grantee may spread a long report across several consecutive
comments.

Bot accounts and accounts outside the grantee set are never the report
author, even if their text looks like a report. An account outside the grant
whose comment reads as a report is still noted, as "not linked to the grant,
not read", so that a listed reviewer or the champion can link it with
`/verify @login`.

When the grantee posted no report, the bot reads in its place the grantee's
comments that give a link or a picture, however short. These never start a
review by themselves, and the gates still see "no report".

Every comment, and the issue body, is read with its HTML blocks turned into
Markdown first, so a report pasted as HTML is read like any other.

**Complete examples — issue body:**

| Situation | Outcome |
|---|---|
| Grantee author, body reads as a report | Issue body is the report |
| Grantee author, body does not read as a report | Falls through to comments |
| Non-grantee author | Body ignored |
| Bot author | Body ignored |

**Complete examples — comments:**

| Situation | Included? |
|---|---|
| Grantee author, comment reads as a report | Yes |
| Grantee author, comment does not read as a report | No |
| Non-grantee author | No — but noted as not linked when it reads as a report |
| Bot author (`renovate[bot]`, `git-vote`, `github-actions`, …) | No |
| Grantee's short comment with a link or a picture, and no report anywhere | Yes — read in place of the report |

---

## 3  Recognising a delivery report text

**Purpose:** Not every long comment is a delivery report. The bot requires
the text to say something was delivered, to hold enough links for a reviewer
to verify the work, and to be in the author's own words rather than quoted
from someone else. This keeps the report list from being polluted by proposal
quotes, review summaries, or brief acknowledgements.

Three tests are applied to a comment's own text (quoted lines stripped — see
section 4). The issue body is tested with a stricter rule, since it may just
be the spec: it needs a delivery word and two or more web links. A comment
needs only a delivery hint (a wider list of words), one link or one picture,
and more than 300 characters — pictures not counted, since the tag of one
attached picture alone has about 130.

**Complete examples — issue body:**

| Situation | Accepted? |
|---|---|
| Delivery word + 2+ web links + not a quote | Yes |
| Delivery word + 1 web link + not a quote | No — body needs 2 web links |
| No delivery word | No |
| Forwarded text ("Originally posted by…") | No |

**Complete examples — comment:**

| Situation | Accepted? |
|---|---|
| Delivery hint + 1+ web link + over 300 chars + not a quote | Yes |
| Delivery hint + a picture and no link + over 300 chars | Yes — a picture counts like a link |
| Delivery hint + 1+ web link + 300 chars or fewer | No — too short |
| Short text that is long only because of its pictures | No — pictures are not counted |
| No delivery hint | No |
| Forwarded text ("Originally posted by…") | No |

**Delivery words recognised (issue body; a comment takes these too):**

| Word or phrase | Notes |
|---|---|
| `delivered` | canonical past-tense delivery |
| `completed` | |
| `evidence` | |
| `released` | |
| `is live` | two-word phrase |
| `merged` | |
| `shipped` | |
| `delivery claim` | two-word phrase |

**Delivery hints recognised (comment only, besides the words above):**

| Word or phrase | Notes |
|---|---|
| `delivery`, `deliverable(s)` | |
| `submission`, `submitting` | |
| `complete`, `evidences` | |
| `milestone 2` (with any number) | |
| `release`, `releases`, `published` | |
| `acceptance criteria` | |
| `documentation of`, `available at`, `available here` | |

---

## 4  Collecting links from the report

**Purpose:** The links in the report point to the evidence the reviewer must
check. The bot extracts links from the report's own text — not from lines
that quote someone else — to avoid counting links the grantee is responding
to rather than providing.

A link is extracted by the Markdown parser: Markdown links `[label](url)`,
autolinks `<url>`, bare addresses, and links written in HTML (`<a href>`).
Images and addresses inside code spans are excluded. Only links whose URL
begins with `http://` or `https://` count as web links. A picture is no link
here, but it does count as evidence when deciding whether a comment can be a
report (see section 3).

Quoted lines (lines that start with `>` after stripping leading whitespace)
are blanked before links are extracted. This prevents a grantee's reply to a
reviewer from pulling in the reviewer's own links. A quote written in HTML
(`<blockquote>`) is turned into `>` lines first, so it is blanked too.

**Complete examples — quoted-line stripping:**

| Line | Kept or blanked? |
|---|---|
| `The code is at https://github.com/acme/sdk.` | Kept |
| `> The code is at https://github.com/acme/sdk.` | Blanked — quoted line |
| `  > Another quoted line.` | Blanked — leading whitespace then `>` |
| `A line that starts with not-a-quote.` | Kept |

---

## 5  Setting the delivery timestamp

**Purpose:** The checks step verifies that the evidence the grantee links was
present before the review. The bot uses the delivery timestamp to decide
which commits count. With a report, the timestamp is when the report last
changed (edited or first posted). With no report, it falls back to when the
issue itself was last updated.

When the report spans multiple comments, the latest timestamp across all of
them is used. An edit is recorded only when it occurred more than one second
after the comment was created, since GitHub rounds some timestamps to the
same second.

**Complete examples:**

| Situation | Timestamp used |
|---|---|
| Report comment, never edited | Comment's creation time |
| Report comment, edited more than 1 s later | Comment's edit time |
| Report comment, updated within 1 s of creation | Comment's creation time (edit not counted) |
| Multiple report comments | Latest of their creation (or edit) times |
| Short comments read in place of a report (section 2) | Latest of their creation (or edit) times |
| No delivery report and nothing read in its place | Issue's `updatedAt` time |

---

## 6  Identifying delivered repositories

**Purpose:** The checks step resolves which commits count as delivered by
reading them from the repositories the report links. The bot identifies these
repositories from the code links in the report (see section 4). Only links
that point into a repository's own code count; a link to an issue or a pull
request of some repository does not make that repository part of the
delivery.

The Fund's own repository (`canton-foundation/canton-dev-fund`) is never
considered a delivered repository, even if the report links to it.

A code link alone is not enough, though: reports also link other projects'
code as their sources. A linked repository outside the upstream organizations
(section 7) is the delivery only when something ties it to the grant:

- its owner is a grantee, the grant's organization, or the owner of a
  repository the proposal names;
- the report pins it to a version (a tag, a release or a commit);
- or it is the only such repository the report links, and the report links
  its files or the issue's title names it.

A repository the report links only once, by some lines of a file
(`blob/…#L10-L20`), is read as a quote and does not count, unless the proposal
or the issue names it or its owner ties it to the grant. When no linked
repository qualifies, a GitHub Pages site (`acme.github.io/widget`) stands for
the repository that publishes it, if its owner or the issue's title ties it to
the grant.

**Complete link examples — does the link point into code?**

| Link | Code link? |
|---|---|
| `https://github.com/acme/sdk/tree/v1.2.0` | Yes — tree link |
| `https://github.com/acme/sdk/commit/abc0123` | Yes — commit link |
| `https://github.com/acme/sdk/releases/tag/v1.0` | Yes — release link |
| `https://github.com/acme/sdk` | Yes — repository page |
| `https://github.com/acme/sdk/issues/7` | No — issue link |
| `https://github.com/acme/sdk/pull/9` | No — pull request link |
| `https://github.com/acme` | No — account page, no repository |
| `https://github.com/canton-foundation/canton-dev-fund/blob/main/proposals/acme.md` | No — Fund's own repository |

**Complete examples — is the linked repository the delivery?** (grantee `acme`)

| Report links | Delivered? |
|---|---|
| `https://github.com/acme/sdk` | Yes — owned by a grantee |
| `https://github.com/other/app` alone | No — a page alone ties nothing to the grant |
| `https://github.com/other/app/releases/tag/v1.0` | Yes — pinned to a version |
| `https://github.com/other/app/blob/main/README.md`, and no other repository outside upstream | Yes — its files, and the only one |
| `https://github.com/other/app/blob/main/Main.hs#L10-L20` and nothing else of it | No — a quote |
| only `https://acme.github.io/widget/` | Yes — `acme/widget`, by its owner |

---

## 7  Excluding upstream-organization repositories

**Purpose:** The Fund's ecosystem has its own upstream organizations that
publish platform code. A link to their repositories in the report usually
means the grantee is pointing reviewers to the upstream code their own
deliverable builds on, not to the deliverable itself. Counting it as a
delivered repository would add false entries to the check.

An upstream-organization repository is included as a delivery only in three
special cases: the proposal or the issue body also names it (meaning the
grant explicitly targets it), its owner matches a grantee login (meaning the
grantee is a contributor to the upstream org), or it is the only repository
the report links (meaning it must be the delivery).

A fourth case covers a grant that belongs to an upstream organization itself,
such as Digital Asset's own: there an upstream repository whose files the
report links, or that it pins to a version, is the delivery too, as long as
the report links no repository outside those organizations.

**Upstream organizations:**

| Organization | Notes |
|---|---|
| `digital-asset` | |
| `canton-network` | |
| `canton-foundation` | |
| `hyperledger-labs` | |
| `daml` | |

**Complete examples:**

| Situation | Included? |
|---|---|
| Non-upstream repository | Decided by the rules of section 6 |
| Upstream repository also named in the proposal or issue body | Yes |
| Upstream repository whose owner matches a grantee | Yes |
| Upstream repository that is the only one the report links | Yes |
| Upstream repository whose files the report links, on the upstream organization's own grant | Yes |
| Upstream repository meeting none of the above | No |

---

## 8  Capping the repository list

**Purpose:** Resolving commits from many repositories would slow the checks
step and could make the review unwieldy. The bot limits the list to the first
few repositories the report links. The order the report's links appear in
decides which repositories are kept, so the grantee implicitly prioritises by
writing the most important links first.

The same repository appearing under different capitalisation or with and
without a `.git` suffix is counted once. The first spelling is kept.

The limit is 6, set by `reposPerReport` in `config/limits.json`. The
repositories past it are listed as not read.

**Complete examples (limit = 6):**

| Report's delivered repositories, in order | Repositories checked |
|---|---|
| `acme/sdk`, `acme/docs`, `acme/cli`, `acme/ui`, `acme/tests`, `acme/bench` | All six |
| `acme/sdk`, `acme/docs`, `acme/cli`, `acme/ui`, `acme/tests`, `acme/bench`, `acme/extra` | First six; `acme/extra` listed as not read |
| `ACME/sdk`, `acme/sdk` | `ACME/sdk` only — duplicates removed |

---

## 9  Tracking later comments

**Purpose:** After submitting a report, a grantee may post follow-up comments
that revise or add to what they said — for example, noting a change in plan
or linking additional evidence. The checks step surfaces these so reviewers
can read them alongside the report.

A comment is a "later comment" when its author matches the report author, it
was posted after the last report comment, and it is not a bot account. Only
the report author's own comments qualify; comments by other grantees or
reviewers posted after the report are not included.

Comments from *before* the report are collected too, for the model to read:
the grantee's own (any member of the team may have posted what an item asks
for there), and those of other accounts, such as an adopter confirming that
they use the work. Bots and listed reviewers are left out of the second group,
unless the report links the reviewer's comment.

**Complete examples:**

| Situation | Included as later comment? |
|---|---|
| Report author's comment with a higher id than the report | Yes |
| Report author's comment with an equal or lower id | No |
| Other grantee's comment posted after the report | No — only the report author qualifies |
| Non-grantee comment posted after the report | No |
| Bot comment posted after the report | No |

---

## 10  Noting the absence of a delivery report

**Purpose:** When the bot finds no delivery report, reviewers need to know
that the checks step is working without one. Rather than silently using the
issue's updatedAt timestamp and an empty link list, the bot adds a note to
the output so the absence is visible.

The note goes by the real report alone: short comments read in its place
(section 2) do not remove it.

With nothing read as the delivery, the bot also gathers what may explain why,
so the comment can point to it: the accounts not linked to the grant that
posted a comment with a link or a picture, and the grantee's comments with
neither (a bare command such as `/verify` does not count). One of those may
be the report the grantee meant to post.

| Situation | Note added? |
|---|---|
| At least one report comment found | No |
| Issue body is the report | No |
| Only short comments read in place of a report | Yes: "The issue holds no delivery report." |
| No report at all | Yes: "The issue holds no delivery report." |
