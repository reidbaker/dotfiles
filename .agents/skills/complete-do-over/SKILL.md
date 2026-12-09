---
name: complete-do-over
description: >-
  Rebuilds a heavily-patched PR from scratch using everything learned in the
  first draft so the final design drops accumulated path dependence, bolted-on
  flags, and review cruft. Use when the user asks for a complete do-over or
  clean-room rewrite of a high-value PR where further local patches make the
  structure worse and the real requirements are clear enough to design cleanly
  from first principles. Expensive (~3x review cost); don't use on routine PRs,
  small fixes, casual "try again" retries, or just to find bugs or duplicate
  model types (use adversarial-review instead).
---

# Complete Do-Over

## Cost and scope guard

`complete-do-over` is expensive: expect roughly **3x turns and tokens** and **3-4x
wall-clock time** compared to an ordinary review pass. Confirm with the user
before running it unless they explicitly requested `complete-do-over`.

**Use `complete-do-over` when:**

- A high-value, multi-file PR has accumulated heavy review rounds, patchwork
  fixes, bolted-on flags, or structural cruft where another local patch makes
  the design worse instead of cleaner.
- The external requirements are well understood, so re-implementing from first
  principles can replace accumulated path dependence with a coherent design.

**Do NOT use `complete-do-over` when:**

- The PR is routine, localized, or already structurally clean.
- You only want to find bugs, missing edge cases, or duplicate model/helper
  types. A clean-room rewrite by the same model converges on the same
  architectural priors and can reproduce the same blind spots. Run
  [`adversarial-review`](../adversarial-review/SKILL.md) instead.

## Workflow overview

| Phase | Owner | Workspace / Ref | Delegation brief | Output |
|---|---|---|---|---|
| 1. Handoff | Initial implementor | Draft checkout `<draft-wt>` (`<BASE_SHA>..<DRAFT_SHA>`) | [references/handoff-brief.md](references/handoff-brief.md) | `<scratch>/handoff.md` (audited for zero leakage) |
| 2. Rewrite | Fresh isolated subagent | Standalone repo `<clean-wt>` initialized strictly at `<BASE_SHA>` | [references/rewrite-brief.md](references/rewrite-brief.md) | Clean-room commit(s) + passing verification |
| 3. Compare | Initial implementor | Read-only across `<DRAFT_SHA>` and `<CLEAN_SHA>` | [references/compare-brief.md](references/compare-brief.md) | `<scratch>/comparison.md` + explicit ship verdict |
| 4. Polish & Gate | Winner branch owner + adversarial reviewer | Winning branch | [`adversarial-review`](../adversarial-review/SKILL.md) | Polished diff, clean review gate, temp repo removed |

## Prerequisites and setup

Pin exact refs from `<draft-wt>` and create an isolated scratch directory
outside the repository before Phase 1 starts:

```bash
BASE_SHA="$(git -C <draft-wt> merge-base <base-branch> <draft-branch>)"
DRAFT_SHA="$(git -C <draft-wt> rev-parse <draft-branch>)"
git -C <draft-wt> status --short
```

1. **Pin immutable SHAs.** Always use `<BASE_SHA>` and `<DRAFT_SHA>`, not
   moving branch names such as `origin/main`. Upstream commits advancing the
   base branch mid-run muddy the side-by-side comparison.
2. **Require a clean draft checkout.** Commit or stash pending edits in
   `<draft-wt>` before pinning `<DRAFT_SHA>` so both comparisons and final
   landing inspect a known tree.
3. **Run the trust gate for untrusted PRs.** Because Phase 2 and Phase 4 build
   and test code, run the trust gate from
   [`adversarial-review`](../adversarial-review/SKILL.md) first if `<draft-branch>`
   contains commits from untrusted authors.
4. **Keep the original draft branch safe.** Never edit, reset, rebase, or
   force-push `<draft-branch>` during Phases 1-3. Store `handoff.md` and
   `comparison.md` in an external scratch directory (`<scratch>/`) so untracked
   files never touch either checkout.

## Phase 1: Implementor handoff prompt

Have the initial implementor — yourself if you built `<draft-branch>`, the
original implementor subagent, or a read-only handoff agent inspecting
`<BASE_SHA>..<DRAFT_SHA>` plus issue/PR requirements — write a self-contained
handoff document at `<scratch>/handoff.md`.

If delegating Phase 1 to a subagent, paste the full text of
[references/handoff-brief.md](references/handoff-brief.md) along with
`<draft-wt>`, `<BASE_SHA>`, `<DRAFT_SHA>`, `<scratch>/handoff.md`, and any
relevant issue or specification links. Do not send only the file path: subagents
may not have access to this skill directory.

The handoff document must satisfy two strict rules:

- **Zero draft leakage.** Never paste code, diffs, pseudocode, or test bodies
  from `<BASE_SHA>..<DRAFT_SHA>`, and never name newly invented internal files,
  classes, functions, or helpers from the draft. Existing symbols and file paths
  on `<BASE_SHA>` are encouraged (inspect them via
  `git -C <draft-wt> show "$BASE_SHA":<path>` so draft edits on disk are never
  mistaken for `<BASE_SHA>` state); genuinely public contractual API/file names
  are allowed only when explicitly marked as external contracts.
- **Separate hard external contracts from open design choices.** Explicitly warn
  against freezing incidental draft decisions (such as an arbitrary internal
  file location, helper signature, or internal option-bag shape) as mandatory
  requirements. Freezing incidental choices forces Phase 2 to inherit the first
  draft's structural flaws.

### Coordinator leakage gate (required before Phase 2)

Before spawning Phase 2, inspect `<scratch>/handoff.md` against both the draft
file list and the full diff (so newly invented internal names inside modified
`M` files are audited alongside newly added `A` files):

```bash
git -C <draft-wt> diff --name-status "$BASE_SHA".."$DRAFT_SHA"
git -C <draft-wt> diff "$BASE_SHA".."$DRAFT_SHA"
```

Check two things:

1. Does `handoff.md` leak any code snippet or any newly invented internal file
   path, class name, type name, or helper name introduced in added (`A`) or
   modified (`M`) files of `<BASE_SHA>..<DRAFT_SHA>`?
2. Are any incidental internal design choices from the draft presented as hard
   external requirements?

Strip or rewrite any leaked or over-constrained items before Phase 2 starts.

## Phase 2: Isolated clean-room rewrite

Initialize a **standalone single-base git repository** at `<clean-wt>` (outside
`<draft-wt>`) containing only `<BASE_SHA>`:

```bash
git init <clean-wt>
git -C <clean-wt> fetch --no-tags --depth=1 \
  --upload-pack="git -c uploadpack.allowAnySHA1InWant=true upload-pack" \
  <draft-wt> "$BASE_SHA"
git -C <clean-wt> checkout -b complete-do-over-<slug> FETCH_HEAD
rm -f <clean-wt>/.git/FETCH_HEAD
git -C <clean-wt> rev-parse HEAD
```

Do **not** use a linked `git worktree add` for Phase 2: linked worktrees share
`.git` objects, refs, and the worktree registry, exposing `<draft-branch>`,
`<DRAFT_SHA>`, and `<draft-wt>` to `git branch`, `git worktree list`, or
`git log --all`. Omit `--depth=1` above if the repository's tests, build
scripts, or version tools require pre-base commit history.

Verify that `git -C <clean-wt> rev-parse HEAD` equals `<BASE_SHA>`. Use a
neutral branch name (`complete-do-over-<slug>`) rather than a descriptive draft
branch name so the branch name itself does not hint at draft implementation
choices.

Spawn a **fresh subagent** with a blank conversation history. Paste into its
prompt:

1. The full text of [references/rewrite-brief.md](references/rewrite-brief.md).
2. The full text of the audited `<scratch>/handoff.md`.
3. Only the standalone checkout path (`<clean-wt>`) and `<BASE_SHA>`.

**Isolation rules for the Phase 2 prompt:**

- Do NOT pass `<draft-branch>`, `<DRAFT_SHA>`, `<draft-wt>`, PR URLs, review
  thread text, or conversation history from the draft.
- Wait for the Phase 2 subagent to implement from scratch, run the entire
  verification suite (including dependency fetch for a fresh checkout), commit
  cleanly on `complete-do-over-<slug>`, and report `<CLEAN_SHA>` plus exact command
  outputs.

## Phase 3: Side-by-side comparison and feedback

Fetch the clean-room branch from `<clean-wt>` into `<draft-wt>` so both
`<DRAFT_SHA>` and `<CLEAN_SHA>` live in `<draft-wt>`'s object store for
side-by-side diffs:

```bash
git -C <draft-wt> fetch --no-tags <clean-wt> "complete-do-over-<slug>:refs/heads/complete-do-over-<slug>"
```

Have the initial implementor (yourself if you built `<draft-branch>`, or the
original implementor subagent who knows the draft's review rounds and subtle
constraints) inspect both implementations side by side against `<BASE_SHA>` and
produce `<scratch>/comparison.md`. If delegating, paste the full text of
[references/compare-brief.md](references/compare-brief.md) along with
`<draft-wt>`, `<clean-wt>`, `<BASE_SHA>`, `<DRAFT_SHA>`, `<CLEAN_SHA>`,
`<scratch>/handoff.md`, and the Phase 2 summary.

Both checkouts stay read-only during Phase 3. The comparison inspects:

```bash
git -C <draft-wt> diff --stat "$BASE_SHA".."$DRAFT_SHA"
git -C <draft-wt> diff --stat "$BASE_SHA".."$CLEAN_SHA"
git -C <draft-wt> diff "$BASE_SHA".."$DRAFT_SHA"
git -C <draft-wt> diff "$BASE_SHA".."$CLEAN_SHA"
git -C <draft-wt> diff "$DRAFT_SHA".."$CLEAN_SHA"
```

The report must contain all four sections, with exact `path:line` citations:

1. **Contract gaps and regressions in the rewrite** — every missing requirement,
   behavioral drift, dropped edge case, missing doc update, or weaker test in
   `<CLEAN_SHA>` compared to `<DRAFT_SHA>`, noting whether each came from a
   Phase 2 omission or a Phase 1 handoff omission.
2. **Architectural wins (rewrite vs. draft)** — concrete structural improvements
   in either direction (module boundaries, data flow, type safety, duplication,
   test clarity, diff footprint).
3. **Shared blind spots (visible only side-by-side)** — **mandatory section**.
   Inspect where both implementations converged on similar logic, ordering
   assumptions, resource lifecycles (such as unclosed sinks/handles), output
   formatting details, swallowed errors, or untested boundaries to surface
   subtle bugs that neither implementation caught alone. If none surface after
   testing concrete hypotheses, list the checked hypotheses and disproving
   `path:line` evidence.
4. **Explicit ship verdict** — pick exactly one path and supply an ordered
   polish checklist:
   - **Ship `complete-do-over` + polish pass**
   - **Keep `draft` + cherry-pick wins**
   - **Hybrid** (name exact files/subsystems from each branch and why)

## Phase 4: Polish, final gate, and cleanup

### 1. Apply the polish pass

If the verdict is close, ambiguous, or requires replacing an open PR, confirm
the choice with the user first. Otherwise apply the numbered polish checklist
(contract gaps, architectural cherry-picks, and shared blind-spot fixes) on the
chosen winning branch:

- For **Ship `complete-do-over` + polish pass** or a **Hybrid** built on
  `complete-do-over-<slug>`: apply polish commits in `<clean-wt>` on
  `complete-do-over-<slug>`, keeping `<draft-branch>` untouched at `<DRAFT_SHA>`.
- For **Keep `draft` + cherry-pick wins** or a **Hybrid** built on
  `<draft-branch>`: apply the cherry-picked wins and shared blind-spot fixes as
  additive commits in `<draft-wt>` on `<draft-branch>` (never rewrite history).

Re-run the full verification suite from `handoff.md` until every command exits
0, and record the resulting commit as `<WINNER_SHA>`.

### 2. Run `adversarial-review` as the final gate

Run one [`adversarial-review`](../adversarial-review/SKILL.md) pass on the
polished winning diff (`<BASE_SHA>..<WINNER_SHA>`) inside the winning checkout
(`<winner-wt>`: `<clean-wt>` or `<draft-wt>`).

This gate is mandatory even when `complete-do-over` wins cleanly. A clean-room
rewrite eliminates *accumulated patch cruft* and *path-dependent edits*, not
*shared model priors*. Two independent implementations by the same model can
share duplicate types, unverified API assumptions, or subtle boundary bugs; an
evidence-gated adversarial review breaks those shared priors.

Fix any surviving findings, re-run `adversarial-review` scoped to the fix diff
(`git -C <winner-wt> diff <reviewed-sha>..<head>`), re-run the full verification
suite, and update `<WINNER_SHA>` to the final verified commit.

### 3. Land safely without losing draft history

- **If `draft` (or a hybrid on `<draft-branch>`) won:** `<draft-branch>` in
  `<draft-wt>` holds `<WINNER_SHA>` — no transfer from `complete-do-over-<slug>` is
  needed.
- **If `complete-do-over` (or a hybrid on `complete-do-over-<slug>`) won:**
  `<draft-branch>` is still untouched at `<DRAFT_SHA>`. First fetch the final
  polished `complete-do-over-<slug>` commits from `<clean-wt>` into `<draft-wt>` (so
  `<draft-wt>` holds `<WINNER_SHA>` with full commit history and remotes):

  ```bash
  git -C <draft-wt> fetch --no-tags <clean-wt> "complete-do-over-<slug>:refs/heads/complete-do-over-<slug>"
  ```

  If no PR is open yet, you may push `complete-do-over-<slug>` from `<draft-wt>` and
  open one directly, or transfer `<WINNER_SHA>` to `<draft-branch>` below. If a
  PR is already open for review, ask the user which landing path they want:

  - **Fresh PR (clean commit history):** push `complete-do-over-<slug>` from
    `<draft-wt>` as a fresh PR and close the superseded draft PR once ready.
    `<WINNER_SHA>` is the exact PR head, so the review-log entry for
    `<WINNER_SHA>` covers the PR directly.
  - **Additive commit on the existing PR branch (preserves PR number and review
    thread anchors without force-pushing):** verify `<draft-wt>` (on
    `<draft-branch>`) is clean and `HEAD` still matches `<DRAFT_SHA>`, then
    apply `<WINNER_SHA>` as a single additive commit:

    ```bash
    git -C <draft-wt> status --short
    git -C <draft-wt> rev-parse HEAD        # must match <DRAFT_SHA>
    git -C <draft-wt> read-tree -m -u HEAD "$WINNER_SHA"
    git -C <draft-wt> commit -m "Replace draft implementation with complete-do-over rewrite"
    LANDED_SHA="$(git -C <draft-wt> rev-parse HEAD)"
    git -C <draft-wt> diff "$WINNER_SHA"    # must be empty
    ```

    `git read-tree -m -u HEAD "$WINNER_SHA"` refuses to overwrite dirty or
    colliding untracked files and stages every addition, edit, and deletion so
    the resulting tree matches `<WINNER_SHA>` without rewriting history.

    **Review-log ancestry note:** `<LANDED_SHA>` has `<DRAFT_SHA>` as its sole
    parent, so `<WINNER_SHA>` is not in `<draft-branch>`'s commit ancestry.
    Ancestry-based readiness checks (such as `bin/pr_triage.dart --ready`, which
    matches `reviewed_sha` in `~/.agents/review-log.jsonl` against PR commits
    and their parents) will report `<LANDED_SHA>` as unreviewed if only
    `<WINNER_SHA>` is logged. After confirming
    `git -C <draft-wt> diff "$WINNER_SHA"` is empty, either log the
    `adversarial-review` entry against `<LANDED_SHA>` in
    `~/.agents/review-log.jsonl` (noting that `<LANDED_SHA>` has an empty diff
    against reviewed `<WINNER_SHA>`) or run Step 2's review gate on
    `<BASE_SHA>..<LANDED_SHA>` before pushing.

### 4. Clean up the temporary checkout

Once the winning commits have been fetched into `<draft-wt>` (or the user
rejects the rewrite), remove the standalone `<clean-wt>` repository and verify
`<draft-wt>` is clean:

```bash
rm -rf <clean-wt>
git -C <draft-wt> status --short
```

Delete the fetched local branch (`git -C <draft-wt> branch -D complete-do-over-<slug>`)
only after its commits are preserved on `<draft-branch>`, merged via a fresh
PR, or explicitly discarded. Keep scratch artifacts outside the repository and
leave zero untracked files inside `<draft-wt>`.

## Anti-patterns

- **Routine use** — paying ~3x cost on a clean or small PR where
  `adversarial-review` is faster and catches shared-prior defects better.
- **Linked worktree for Phase 2** — using `git worktree add` shares `.git`
  objects, refs, and worktree metadata, leaking `<draft-branch>` and
  `<DRAFT_SHA>` into the clean-room checkout.
- **Draft leakage in Phase 1** — pasting code or naming newly invented draft
  files, classes, or helpers (in added or modified files) in `handoff.md`,
  anchoring Phase 2 to the draft.
- **Freezing incidental decisions** — stating an internal file placement or
  helper signature from the draft as a hard contract, causing Phase 2 to inherit
  the draft's structural flaws.
- **Drifting base branch** — branching Phase 2 from a moving branch name instead
  of pinned `<BASE_SHA>`, mixing upstream churn into Phase 3 comparisons.
- **Skipping shared blind spots** — comparing rewrite vs. draft as a scorecard
  without checking where both implementations made the same subtle mistake.
- **Skipping `adversarial-review` in Phase 4** — assuming fresh code needs no
  adversarial gate; clean-room rewrites remove cruft, not shared model priors.
- **Clobbering `<draft-branch>`** — overwriting, resetting, or force-pushing the
  original branch before the verdict and final review gate pass.
