---
name: pr-triage
description: Identifies and prioritizes GitHub Pull Requests that need attention across authored work and review queues, and checks whether a PR is ready to call ready (`--ready`). Use when the user asks "what PR needs my attention next", "check my PRs", "triage my pull requests", or wants to review active pull request queues.
metadata:
  internal: true
---

# PR Triage Skill

## Purpose
Finds open GitHub pull requests across the configured accounts plus incoming
review requests, sorts them by how urgently they need an action, and presents
the live prioritized queues directly in chat. Do not write queue state to a file
or artifact on disk; PR queue state goes stale quickly and must always be
queried live.

Tier names and action strings below are generated from the enums in
`lib/src/pr_triage/models/triaged_item.dart`. That file is the source of truth;
if the two disagree, the code wins.

---

## Setup

Config lives at `.agents/skills/pr-triage/resources/config.yaml`, which is
gitignored. On a fresh clone it does not exist, so create it first:

```bash
cp .agents/skills/pr-triage/resources/config.example.yaml \
   .agents/skills/pr-triage/resources/config.yaml
```

Then set `accounts:` to the GitHub logins to triage (and optionally
`agent_accounts:` when your automated agent logins do not follow the default
`*-agent` suffix convention; set `agent_accounts: []` to disable that default).
Without a config the tool falls back to the single authenticated `gh` user and
prints a warning to stderr.

Resolving `team_orgs` into teammate logins needs a token with the `read:org`
scope. Without it the run still succeeds, falls back to the static
`team_members` list, and warns.

---

## Priority Ordering Rules

Ranks are queue-local. A My Work rank 4 is not more or less urgent than a
Review Queue rank 4; the two queues are ordered independently and never
interleaved.

**Non-PR checks.** Checks listed in `non_pr_checks` (default `tree-status` and
`Check Code Freeze`, matched case-insensitively and exactly) report the state
of master or the release process, not the PR. They never count as the PR's CI
failing in any rule below, and reasons never call them "CI failing"; they
appear as a note such as `tree-status red (repository state, not this PR)`.
When they are the only red checks, the PR's CI is treated as not failing but
also not green: GitHub's rollup reports a failure ahead of pending checks, and
only failing check names are kept, so the PR's own checks may still be
running. A red rollup with no named failing check still counts as failing.

**Threads between your own accounts.** Feedback you leave on your agent's PR
is work for the agent, so it counts like any other thread. Once one of your
accounts has approved (and has not since requested changes or had the
approval dismissed), threads where only your configured `accounts` commented
stop counting: the PR waits on other reviewers or CI, not on you. Threads with
any other commenter, or whose comments could not all be read, always count.
"Unresolved threads" in My Work below means threads that count under this
rule.

**Stale base commits.** Repositories configured in `max_base_commit_age_days`
(default `kDefaultMaxBaseCommitAgeDays` in
`lib/src/pr_triage/models/triage_config.dart`, mirroring
`stale_pr_protection_in_days_for_base_refs` in
`flutter/.github/autosubmit/autosubmit.yml`) reject `autosubmit` when the PR's
base commit (`baseRefOid` / REST `base.sha` author date) reaches or exceeds the
configured calendar-day limit for its target branch (release/cherry-pick
branches not listed in the map are unaffected; `{}` disables the check). When a
primary My Work PR hits this limit, `pr_triage` adds a warning to `warnings`
and `reason`; on **Ready to Merge**, it also replaces `[Action: Merge]` with
`[Action: Merge latest <baseRef> before merging]` so the author merges the base
branch before applying `autosubmit`.

### 1. My Work (Authored Pull Requests)
1. **Ready to Merge**: Approved, CI positively green, zero unresolved threads,
   not merge-blocked, not draft. A PR whose only red checks are
   `non_pr_checks` does not qualify; see tier 2.
   * *Action*: `[Action: Merge]` (or `[Action: Merge latest <baseRef> before merging]`
     when the base commit is stale)
2. **Waiting on CI/CD Task / Action Required**: An author action is needed
   before CI can run or finish, or the PR is held by repository state. Three
   causes: the repository gates presubmits behind a trigger label (see
   `presubmit_triggers`) and no checks have run; a `cicd_blocked_labels`
   label is applied; or the PR is approved, mergeable and has no unresolved
   threads, but the only red checks are `non_pr_checks` (the merge waits for
   the tree). Never fires on drafts.
   * *Action*: `[Action: Unblock CI/CD task / Trigger CI]`, or
     `[Action: Waiting for tree to go green / freeze to resolve]` for the
     label and repository-state causes.
3. **Draft Ready for Review (CI Green)**: Draft with green CI, no conflicts,
   no blocking reviews, and no unresolved threads. It looks finished and was
   probably never marked ready.
   * *Action*: `[Action: Mark ready for review & notify reviewers]`
4. **Agent PR Ready for Your Review**: Non-draft PR authored by a configured
   agent account (or requesting another configured account as reviewer), CI
   green (or no checks configured), no merge conflicts, no unresolved threads,
   and not yet approved by your human account.
   * *Action*: `[Action: Review & approve agent PR]`
5. **Failing CI (Flaky candidate)**: Every failing PR check (ignoring
   `non_pr_checks`) matches `flaky_test_keywords`.
   * *Action*: `[Action: Investigate/re-run flaky CI]`
6. **Approved with Minor Comments**: Approved but with unresolved threads.
   * *Action*: `[Action: Address minor comments & land]`
7. **Failing CI (Needs Code Fix)**: PR check failures that are not flaky.
   * *Action*: `[Action: Fix failing tests/lints]`
8. **Substantial Review Feedback / Changes Requested**: An active blocking
   review, or several unresolved threads.
   * *Action*: `[Action: Address review feedback]`
9. **Stalled in Review (>= threshold business days)**: Awaiting review for at
   least `stale_review_business_days`, counted from the most recent review
   request.
   * *Action*: `[Action: Ping reviewer(s)]`
10. **In Review (within normal window)**: Awaiting review, still inside the
    threshold.
    * *Action*: `[Action: Awaiting review]`
11. **Active Draft / WIP (Primary Repo)**: A draft that is genuinely
    unfinished. The reason string names what is outstanding.
    * *Action*: `[Action: Resume development / Work in progress]`
12. **Repository Not In primary_orgs**: A real repository, just not one being
    tracked. Distinct from a personal fork.
    * *Action*: `[Action: Low urgency - add repo to primary_orgs to promote]`
13. **Personal Fork / POC**: The repository is owned by one of the configured
    accounts, or the PR was demoted via `pr_overrides`.
    * *Action*: `[Action: POC / Fork - Low urgency]`

### 2. Review Queue (Other People's Work)
Terms used below:
* **Asked by name**: one of the configured accounts is in the PR's requested
  reviewers. GitHub's `review-requested:` search also matches requests sent to
  a team you belong to; those are not asked by name.
* **Team-only**: only a team was asked. You were not asked by name, are not an
  assignee, and have never reviewed the PR.
* **Crowded**: at least `crowded_review_threshold` distinct people other than
  you (requested reviewers plus human reviewers; default 4).
* **Merge conflicts** rule a PR out of tiers 3, 4 and 6; it falls to Other with
  a "needs rebase" reason instead.
* **@-mentioned**: a human other than you wrote a PR conversation comment
  (one of the last 15) that mentions one of the configured accounts. Emails
  and team mentions such as `@flutter/android-reviewers` do not count; bot
  comments do not count.

1. **Re-Review Ready (Feedback Addressed)**: You reviewed before, the author
   has pushed since, and a re-review is requested.
   * *Action*: `[Action: Re-review and sign off]`
2. **Asked for Your Review (@-mention)**: You were @-mentioned within
   `mention_window_business_days` (default 10) and have not reviewed since
   that comment. Checked before every rule except repository scoping,
   overrides and Re-Review Ready, so draft state, merge conflicts, failing CI
   and team-only requests do not bury it. The reason quotes the comment and
   lists approvals from others, draft state, conflicts and CI failures. Days
   are counted from the comment.
   * *Action*: `[Action: Review - you were asked directly]`
3. **Teammate PR Review**: Author is a teammate, resolved from `team_orgs` or
   listed in `team_members`. CI not failing, no merge conflicts.
   * *Action*: `[Action: Review team PR]`
4. **Clean External Contributor PR**: Non-teammate, CLA signed, not draft, no
   blockers, CI not failing, no merge conflicts.
   * *Action*: `[Action: Review external PR]`
5. **Waiting on Author Response**: A `waiting_labels` label is applied.
   * *Action*: `[Action: Awaiting author updates]`
6. **Draft PR in Review Queue**: Review requested on something not yet marked
   ready, without merge conflicts.
   * *Action*: `[Action: Deprioritized - Awaiting author to mark ready for review]`
7. **Co-Reviewer Stalled**: You were asked by name, and another reviewer asked
   by name has not reviewed for at least `stale_co_reviewer_business_days`
   (default 10), counted from the most recent review request. Not draft, no
   merge conflicts. Failing CI does not rule it out. When a higher tier wins
   (for example Clean External), its reason ends with the stalled reviewers
   and "(ping or reassign)" so the ping is not lost.
   * *Action*: `[Action: Ping co-reviewer(s) or reassign]`
8. **Blocked External PR (CLA/Blockers)**: Unsigned CLA or blocking reviews
   from the team.
   * *Action*: `[Action: Low priority (blocked)]`
9. **Review in Repository Not In primary_orgs**
   * *Action*: `[Action: Low urgency - add repo to primary_orgs to promote]`
10. **Personal Fork Review**
    * *Action*: `[Action: Fork Review - Low urgency]`
11. **Other / Backlog**: Includes PRs with merge conflicts or failing CI.
    * *Action*: `[Action: Monitor]`
12. **Team-Only Request (not addressed to you)**: Checked before every rule
    except repository scoping, overrides and the @-mention rule, so a
    team-only draft cannot rank as tier 6. Uncrowded requests sort before
    crowded ones. The reason names the teams, the head count, and any
    conflicts or draft state.
    * *Action*: `[Action: Low priority - team request, not addressed to you]`

---

## Execution Procedure

### Step 1: Run the CLI
Run from the `devconfig` repository root (`~/devconfig`, where this skill lives at
`<root>/.agents/skills/pr-triage`):
```bash
(cd ~/devconfig && dart run bin/pr_triage.dart)
```
Useful flags: `--pr <owner/repo#number>` (repeatable or comma-separated, or a
GitHub PR URL) to triage only specific PRs, `--config` for an alternate config
path, `--limit` to change how many PRs are fetched per query (GitHub caps this
at 100), `--top` to change how many highlights each queue reports.

### Step 2: Parse the results
JSON goes to stdout; warnings go to stderr. Read stderr too, it is where an
incomplete run announces itself.

* `top_my_work` and `top_review_queue`: flat compact references (`item['number']`,
  `item['repo']`, `item['title']`, `item['url']`, `item['tier_name']`,
  `item['action_prompt']`, `item['reason']`, `item['business_days_elapsed']`,
  plus optional `item['warnings']` when non-empty), sorted by tier rank, then
  by days elapsed descending.
* `my_work` and `review_queue`: full lists where PR metadata is nested under
  `item['pr']` (`item['pr']['number']`, `item['pr']['url']`,
  `item['pr']['base_ref_name']`, `item['pr']['base_commit_date']`, etc.)
  alongside top-level `tier_name`, `action_prompt`, `reason`, and optional
  `warnings`.
* `truncated`: true when GitHub had more matches than `query_limit` returned.
  Say so in the report rather than presenting a partial queue as complete.
* `warnings`: non-fatal problems worth repeating to the user.

### Step 3: Present the live queues in chat
* **Do not use tables, and do not save `pr_triage_report.md` or queue state to disk.**
* **Section 1: Top 3 for My Work (Authored PRs)**
  * Numbered Markdown links: `[#123: Title](https://github.com/org/repo/pull/123)`.
  * Include the action prompt verbatim from `action_prompt`.
  * Add the tier and a one-sentence rationale from `reason`.
* **Section 2: Top 3 for Review Queue (Other People's Work)**
  * Same format. If empty, say *No pending review requests found.*
* Include additional tiers in chat only when the user asks for the full queue or a specific repo/tier, and note any `warnings` or `truncated: true`.

### Step 4: Offer next actions
* Ready to merge: offer to merge.
* Blocked on a CI/CD task: offer to apply the trigger label or approve the run.
* Flaky failure: offer to inspect logs and re-run.
* Stalled: offer to draft a ping comment.

---

## Unanswered Reviewer Feedback (`--threads`)

Run this before you end a review round and before you give the user a task
list. Comments arrive mid-round and land on PRs that merge minutes later, so
re-check every time.

```bash
(cd ~/devconfig && dart run bin/pr_triage.dart --threads --repo <owner/repo> --agent <login> \
  [--author <login>] [--pr <owner/repo#N>] [--since <ISO time or 6h>] [--include-merged 2d] [--ignore-author <login>] [--json])
```

On large repositories such as `flutter/flutter`, pass `--author <agent-login>`
or `--pr <owner/repo#N>` so only your tracked PRs are scanned rather than every
open or recently merged PR in the repository. When passing `--pr` explicitly,
include any recently merged PRs you want checked (`--pr` scans only the listed
PRs and skips closed-unmerged PRs).

It lists, per PR: unresolved review threads whose last comment is not from
`--agent` (outdated ones are marked), non-empty human review bodies, and
non-bot PR comments. PRs merged within `--include-merged` appear in a separate
section; their feedback needs a follow-up PR. On a merged PR an `--agent` reply
posted after the merge counts as an answer only if it links PRs or issues (`#N` or a GitHub URL) that
are all merged or closed; otherwise the thread stays listed with the reason,
such as `[follow-up #130 still open]`. `--ignore-author` (repeatable)
treats a login like the agent, for example to see reviewer threads answered
only by the maintainer.

A non-zero exit or any `FETCH FAILURE` line means the report is incomplete.
Do not call the round done until a run exits 0.

---

## Readiness check (`--ready`)

```bash
(cd ~/devconfig && dart run bin/pr_triage.dart --ready --agent <login> \
  --pr <owner/repo#N>[,<owner/repo#N>] [--ignore-author <login>] [--review-log <path>] [--config <path>])
```

`--agent` is required. Answerers are `--agent` and the `--ignore-author`
logins. Prints `READY <pr>` or `NOT READY <pr>: <reasons>` for each PR; exits 1
if any PR is not ready. `READY` needs all three:

1. Every non-merge commit on the PR is covered by an `adversarial-review` entry
   for that repo in `~/.agents/review-log.jsonl` (an entry covers its
   `reviewed_sha` and every ancestor; short SHAs match as prefixes).
2. No open inline review thread whose last human comment is not from an
   answerer. Only an answerer's reply or resolving the thread settles it. A
   push alone answers nothing, and neither does a reply from the user.
   `--ready` does not judge whether a comment such as "+1 please fix" or "fine
   as is" leaves work.
3. No human reviewer's latest approval or change request is `CHANGES_REQUESTED`
   (a later plain comment does not clear it).

Under the `NOT READY` line, each waiting thread is printed with who spoke last,
the URL, and an excerpt, then one line on how to answer it:

```text
NOT READY <owner/repo#N>: 1 open review thread ends with a comment from someone other than the answerers
  - reidbaker at <thread URL>: "+1 please fix"
  <how to answer>
```

How to answer: judge each thread and push any fix it needs. Then, when the user
you work for spoke last, reply in the thread with the fix SHA, or say that no
change is needed. When another human spoke last, draft the reply for the user
to post; that thread waits until it is resolved.

When the PR's base commit meets or exceeds `max_base_commit_age_days` (from
`--config`, auto-discovered `config.yaml`, or `kDefaultMaxBaseCommitAgeDays` in
`lib/src/pr_triage/models/triage_config.dart`), `--ready` prints an indented
`WARNING:` line under the verdict without changing `READY` or the exit code: a
PR can still be ready for human review even though its base branch must be
merged before `auto-submit` will land it.

Not checked: PR-level comments, review bodies without `CHANGES_REQUESTED`, and
conflict fixes inside merge commits (review those by hand). PRs with 250+
commits are `NOT READY` because GitHub lists only 250.
