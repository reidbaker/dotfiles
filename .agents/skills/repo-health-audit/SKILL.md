---
name: repo-health-audit
description: >-
  Scores a GitHub repository's project-level health (planning for bugs,
  releases, tooling and developer experience, ownership per piece, written
  contracts) from its git, GitHub and GitHub Actions history, and names the few
  investments that would most improve it. Use when asked to evaluate a repo's
  quality as a whole, run a repo health check or scorecard, or re-run last
  month's audit. Don't use to review a single PR (use persona-review or
  adversarial-review) or to audit code structure such as import cycles.
---

# Repo health audit

Code quality is a property of the project, not of each change. Per-PR review
catches some bugs, but a codebase stays healthy because someone plans how bugs
get caught, merged fixes reach users, contributors can work safely, each piece
has an owner, and its contracts are written down and tested. This skill
measures those things from history and turns them into a one-page scorecard
that informs a decision, not a backlog.

Code structure (layering, cycles, duplication, public API shape) belongs to a
structural review. Don't assess it here, but say so in the scorecard and link
that review if one exists. To start one, use the long-running prompt in
[references/architecture_entropy_prompt.md](references/architecture_entropy_prompt.md),
which produced the skills_lint refactor stack.

## Rules

- Read-only. Post nothing, file no issues, push nothing. Draft any issue text
  in the report for the user to file.
- Work in a fresh clone in your scratch directory, never in a checkout another
  session may be using, and write every output file to scratch.
- Every grade needs evidence: counts, dates, and links to PRs, issues,
  commits or CI runs.
- Never present "not found" as zero. If a metric could mean two things (no
  users, or no way for users to report; no coverage gate, or a gate outside
  the workflows), say which you could not tell apart and list it under
  **Not measured**.
- Releases: never recommend a calendar cadence. If you recommend automation
  anywhere (releases, CI, triage), make it per PR or on demand.

## 1. Collect the numbers

```sh
git clone -q https://github.com/<owner>/<repo> <scratch>/<repo>
cd ~/devconfig && dart run bin/repo_health.dart -r <owner>/<repo> \
  -c <scratch>/<repo> [--days 180] [--workflow <ci-file>.yaml] \
  > <scratch>/metrics.json
```

`metrics.json` has release state (latest tag reachable from HEAD, merged
changes since it, how long the oldest has waited), PR authors and human
reviewers (bots are counted separately and never count as a review), issue
intake, open count and backlog by month, CI failure rate and duration, and
every coverage threshold found in `.github/workflows`. `truncated` lists any
section that hit its fetch limit; treat those numbers as lower bounds.
Shorten `--days` when the repo is younger than the window.

For ownership per piece, pass `--pieces <dir>` (repeatable; default `.`).
Each subdirectory of each `<dir>` is one piece, and the files directly in
`<dir>` form a `<dir>/*` piece. Pick the level where responsibilities split,
for example `--pieces . --pieces packages/<pkg>/lib/src`. `ownership` lists,
per piece and busiest first: commits in the window, human authors, human
reviewers of those commits' PRs, the busiest reviewer's share, days since
anyone last touched it, and its CODEOWNERS owners (null when there is no
CODEOWNERS file). Pieces with no commits stay in the list; they are the ones
most likely to be unowned.

## 2. Judge each area

Grade each area Strong, OK or Weak. The script gives counts; the judgment is
yours.

1. **Planning for bugs.** List the bug fixes in the window. For each, find how
   it was caught (test, reviewer, user issue, downstream repo, an agent's own
   audit), how long it was live (`git log -S` for the introducing commit), and
   whether the fix added a test that fails without it (a changed test file is
   not proof). Bugs that passed review and lived a long time are the strongest
   signal. Compare `coverage_gates` with the real coverage from the latest CI
   run.
2. **Releases.** Judge whether merged fixes reach users promptly and how much
   manual work a release takes (count the steps in the release doc and the
   PRs each release needs), and check that every distribution channel shows
   the same version.
3. **Tooling and developer experience.** CI failure rate and duration, flaky
   reruns, and whether the contributor docs and any definition-of-done skill
   match what CI enforces. List checks CI runs that the docs omit, and steps
   the docs require that CI cannot check.
4. **Ownership per piece.** First check `prs.top_reviewer_share`. At 0.8
   or above, one person reviews nearly everything, and per-piece reviewer
   columns only repeat that (on skills_lint every piece was the same
   reviewer): report the single owner, drop the reviewer columns, but still
   list dormant pieces and CODEOWNERS mismatches, which don't depend on who
   reviews. Below 0.8, read the full `ownership` list: it is where a
   reassuring repo-wide number hides pieces one person carries (on
   flutter/flutter a repo-wide 0.08 hid 37 pieces at 0.3–0.8) and dormant
   pieces nobody owns. `top_reviewer_share` is null for pieces with fewer
   than 5 human PRs, and `bot_commits` separates autorollers from people.
   For each piece that stands out: who changed and reviewed it, when it was
   last touched, whether it has tests, and whether CODEOWNERS names a human
   who actually reviews it (a bot or agent account, or someone who never
   reviews, is not an owner). CODEOWNERS matching is per directory and skips
   file globs, so a missing owner may be a gap in matching. Also check who
   files issues and whether users have a way to (templates, labels, a
   documented channel).
5. **Written contracts.** For each external contract (rule behavior, config
   schema, output formats, exit codes, versioning policy), check that it is
   documented and that a test fails if a contributor breaks it.

## 3. Write the scorecard

Save `<repo>_health.md` in your artifact directory:

```markdown
# <repo> project health — <date> (window: <n> days)

**Decision this informs:** <e.g. find a second owner, cut a release now>

| Area | Grade | Key evidence |
|---|---|---|
Structure: not assessed here (<link to structural review, or "none; see references/architecture_entropy_prompt.md">).

## <Area> — <Grade>
- 2–4 evidence bullets with links.

## Top investments
1. What, the specific bug, delay or broken contract from the evidence that it
   would have prevented, and rough size. (At most 3, ranked by that impact.)

## Not measured
## Change since last audit
```

Before saving, check every investment against the **Rules**: no calendar
cadence, automation only per PR or on demand, and each one cites evidence.
Drop any investment you can't tie to a specific escape.

When a previous scorecard exists, fill **Change since last audit** with the
evidence that moved, not only the grades: a smaller backlog from closing
issues unread, or a higher coverage gate without new tests, is not
improvement. Compare `metrics.json` field by field; if a field is missing
from either run, say so instead of reporting no change. Otherwise omit the
section.
