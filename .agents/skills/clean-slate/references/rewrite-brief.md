# Phase 2: Clean-Room Rewrite Brief

You are implementing a feature or fix from scratch in a clean git worktree
checked out at `<BASE_SHA>`. Another implementation exists elsewhere, and you
are intentionally isolated from it so you can design the cleanest possible
solution from first principles without inheriting accumulated patch cruft.

## Inputs from the coordinator

Use the clean worktree path (`<clean-wt>`), pinned base commit (`<BASE_SHA>`),
and the full handoff specification pasted below your task prompt.

## Clean-room isolation rules

- Work strictly inside `<clean-wt>` on its checked-out `clean-slate-<slug>`
  branch.
- Do **NOT** inspect other local or remote branches, `git branch -a`,
  `git log --all`, `git reflog`, `git stash`, sibling worktrees, or open PRs
  for this change.
- Do **NOT** push to any remote or open a PR.

## Workflow

1. **Verify the clean starting point.**

   ```bash
   git -C <clean-wt> rev-parse HEAD
   git -C <clean-wt> status --short
   ```

   Confirm `HEAD` matches `<BASE_SHA>` and the tree is clean before making
   edits.

2. **Study `<BASE_SHA>` before designing.** Read the repository's `AGENTS.md`
   (or contributing docs), existing modules referenced in the handoff prompt,
   CI workflows, and adjacent tests. Match the repository's idioms and
   architecture boundaries rather than inventing a parallel style.

3. **Design from first principles.**
   - Satisfy every item in **Hard external contracts** and **Edge cases and
     tricky scenarios** from the handoff specification.
   - Use the **Open design space** to pick the simplest, most cohesive module
     boundaries, data types, and control flow. Prefer deep, well-typed modules
     over thin pass-through wrappers or boolean-flag sprawl.
   - Parse external inputs once at the boundary into typed structures; keep
     each default or invariant in a single canonical location.

4. **Implement code, docs, and tests cleanly.**
   - Include every documentation or changelog update required by the repository
     conventions or external contracts.
   - Write behavior-focused tests covering normal paths and every listed edge
     case. Avoid brittle assertions pinned to incidental internal structure.
   - Keep resource lifecycles explicit (close open sinks/handles, clean up
     temporary directories, avoid leaked state across tests).

5. **Run the full verification suite.**
   - Run the dependency fetch command first (fresh worktrees lack fetched
     packages/artifacts).
   - Run every verification command listed in the handoff specification and
     wait for every command to exit 0. Do not weaken assertions, disable lints,
     or skip checks to make a command pass.

6. **Commit cleanly on the assigned branch.**
   - Confirm `git -C <clean-wt> status --short` shows no untracked scratch
     files.
   - Commit your work cleanly on the checked-out `clean-slate-<slug>` branch.
   - Do not push, rebase, or touch any other branch.

## Required output format

Report the following in your final response:

1. **Branch and commit SHA:** branch name and `<CLEAN_SHA>` (`git rev-parse HEAD`).
2. **Diff stat:** output of `git diff --stat <BASE_SHA>..HEAD`.
3. **Design choices:** brief bullet list explaining the key structural choices
   you made in the open design space and why.
4. **Handoff ambiguities:** any under-specified contract or edge case you
   encountered, and the decision you made for each (or "None").
5. **Verification results:** every verification command run, its exit code, and
   its concise output tail.
