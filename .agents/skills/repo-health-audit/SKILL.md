---
name: repo-health-audit
description: >-
  Scores a repository's project-level health (planning for bugs, releases,
  tooling and developer experience, ownership and user needs, written
  contracts) from its git and GitHub history, and names the few investments
  that would most improve it. Use when asked to evaluate a repo's quality as a
  whole, run a repo health check or scorecard, or re-run last month's audit.
  Don't use to review a single PR (use persona-review or adversarial-review)
  or to audit code structure such as import cycles or module boundaries.
---

# Repo health audit

Code quality is a property of the project, not of each change. Per-PR review
catches some bugs, but a codebase stays healthy because someone plans how bugs
get caught, releases reach users, contributors can work safely, each piece has
an owner, and its contracts are written down and tested. This skill measures
those five things from history and turns them into a one-page scorecard.

Leave code structure (layering, cycles, duplication, public API shape) to a
structural review. If one is in progress, skim its report only to avoid
repeating it.

## Rules

- Read-only. Post nothing, file no issues, push nothing. Draft any issue text
  in the report for the user to file.
- Work in a fresh clone in your scratch directory, never in a checkout another
  session may be using.
- Every grade needs evidence: counts, dates, and links to PRs, issues,
  commits or CI runs. Say what you could not measure and why.

## 1. Collect the numbers

```sh
git clone -q https://github.com/<owner>/<repo> <scratch>/<repo>
cd ~/devconfig && dart run bin/repo_health.dart -r <owner>/<repo> \
  -c <scratch>/<repo> [--days 180] [--workflow <ci-file>.yaml] > metrics.json
```

`metrics.json` has release state (tags, unreleased commits, how long the
oldest unreleased commit has waited), PR authors and reviewers with the
busiest reviewer's share, issue intake and backlog by month, CI failure rate
and duration (with the oldest run sampled, since `gh run list` caps history),
and every coverage threshold in the workflows. Shorten `--days` when the repo
is younger than the window.

## 2. Judge each area

Grade each area Strong, OK or Weak. The script gives counts; the judgment is
yours.

1. **Planning for bugs.** List the bug fixes in the window. For each, find how
   it was caught (test, reviewer, user issue, downstream repo, an agent's own
   audit), how long it was live (`git log -S` for the introducing commit), and
   whether the fix added a regression test. Bugs that passed review and lived
   a long time are the strongest signal. Compare the coverage gate in
   `coverage_gates` with the real coverage from the latest CI run.
2. **Releases.** Judge whether merged fixes reach users promptly and how much
   manual work a release takes (count the steps in the release doc and the
   PRs each release needs), and check that every distribution channel (pub.dev,
   Homebrew, GitHub releases) shows the same version. Do not recommend a
   calendar cadence. If you recommend automation, recommend releasing per PR
   or on demand, and only when manual steps are the bottleneck.
3. **Tooling and developer experience.** CI failure rate and duration, flaky
   reruns, and whether the contributor docs and any definition-of-done skill
   match what CI enforces. List checks CI runs that the docs omit, and steps
   the docs require that CI cannot check.
4. **Ownership and user needs.** Who writes and who reviews. A busiest
   reviewer share near 1.0 means one person is the bus factor. Who files
   issues: only maintainers and agents means no outside users report
   problems yet. Look at backlog age, issue templates and labels, and parts of
   the code nobody has touched or tested.
5. **Written contracts.** For each external contract (rule behavior, config
   schema, output formats, exit codes, versioning policy), check that it is
   documented and that a test fails if a contributor breaks it.

## 3. Write the scorecard

Save `<repo>_health.md` in your artifact directory:

```markdown
# <repo> project health — <date> (window: <n> days)

| Area | Grade | Key evidence |
|---|---|---|

## <Area> — <Grade>
- 2–4 evidence bullets with links.

## Top investments
1. What, why (which area it fixes), rough size.
(at most 3, ranked by expected impact)

## Not measured
## Change since last audit
```

When a previous scorecard exists, fill **Change since last audit** with the
grades and numbers that moved. Otherwise omit it.
