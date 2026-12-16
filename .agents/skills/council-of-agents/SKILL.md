---
name: council-of-agents
description: >-
  Runs a multi-agent council over the swarm board where several agents (often
  distinct models on high or extra-high effort) investigate a hard problem
  independently first, seal their findings without peeking at peers, and then
  cross-check and synthesize one working answer. Use ONLY when the user
  explicitly asks for a council of agents. Expensive; don't use for routine
  tasks or PR reviews (use adversarial-review instead).
---

# Council of Agents

Use this pattern only when the user explicitly asks for a council (open-ended
root-cause investigations, messy long-lived issues, or major design tradeoffs).
For PR reviews use [`adversarial-review`](../adversarial-review/SKILL.md).

## Setup

1. Read the `swarm` skill if you have not loaded it this session.
2. Call `swarm{action:"models", all:true}` to match requested model families and
   effort tiers and check `quota_remaining`. Never silently swap a requested
   model; ask if the user did not specify models or effort, and warn if quota is
   critically low.
3. Call `swarm{action:"status"}`, set a title with `swarm{action:"title"}`, and
   follow the `swarm` skill's `monitor` rule (reuse an existing `monitor` rather
   than adding a duplicate).
4. Pick an external scratch dir (`<scratch>/council-<slug>/`, outside any repo)
   and pin the shared baseline ref (`origin/main`, `origin/master`, or a commit
   SHA) so every councilor investigates the same code.

## Phase 1: Sealed independent investigation

Prevent early anchoring: nobody sees peer findings until every seat seals.

1. Spawn all councilors in parallel in one turn (`swarm{action:"add"}`) with
   identical framing, pinned models, `workspace:"inherit"` for read-only work
   (`workspace:"share"` only for concurrent edits/builds), and per-member paths
   `<name>_analysis.md` and `<name>_work/`. State read-only boundaries plainly.
2. Require **no peeking and zero findings on the board**: councilors must not
   read peer files or post theories, citations, or summaries during Phase 1.
   When finished, each posts only a 1-line seal:
   `@coordinator [PHASE 1 DONE] Sealed <name>_analysis.md.`
3. **Keep Phase 1 helpers off the board:** Prefer private `invoke_subagent`. If
   a councilor spawns a helper via `swarm{action:"add"}`, require opaque names
   (`<name>-h1`), neutral briefs with zero hypotheses (briefs are public), writes
   only inside `<name>_work/`, a 1-line zero-finding seal, and killing the helper
   once absorbed.
4. Show the user the live board on the launch turn and end the turn
   (`post_message`, `read_board`, and `swarm_wait` unlock on the next turn).

## Gate and Phase 2: Peer challenge and synthesis

1. **Coordinator gate:** Wait for every `[PHASE 1 DONE]`, confirm every
   `<name>_analysis.md` exists and is non-empty on disk, and kill any surviving
   Phase 1 `swarm` helpers. Nudge stalled members by `@<name>` without sharing
   peer findings; if a member hits quota exhaustion, tell the user before
   switching its model.
2. **Step 1 (Critiques, `consensus.md` locked):** Tag each councilor explicitly
   (avoid `@all` when `monitor` or other workers are present) with all sealed
   file paths. Each reads all peer files and posts one concise critique citing
   primary sources (`path:line`, commits, commands): unique verified catches to
   adopt, factual discrepancies resolved against source, and real tradeoffs.
   Never average away factual conflicts.
3. **Step 2 (Single scribe and rev-tracked sign-off):** Once critiques settle,
   assign one `@<scribe>` to write `<scratch>/council-<slug>/consensus.md`
   (`rev 1`) and tag every non-scribe peer for verification. Each non-scribe
   peer posts `@coordinator [CONSENSUS SIGNED OFF rev N]` or
   `@<scribe> [OBJECTION rev N]` with primary-source evidence.
4. **Revisions and loop cap:** Revising to `rev N+1` invalidates earlier
   sign-offs; `@<scribe>` must re-tag all non-scribe peers. After 2 revision
   cycles (`rev 3`), record any unresolved judgment call under **Open
   Decisions** with both stances so all peers can sign off on accurate
   representation.

## Finish and cleanup

1. Verify every non-scribe peer signed off on the scribe's latest `rev K`, and
   read `consensus.md` yourself.
2. Post `[done] <short summary>` with no `@` mentions so `monitor` quiets.
3. Capture or land any `workspace:"share"` work first (`kill` deletes `share`
   workspaces). Then check `swarm{action:"status"}` and kill every councilor
   **plus any `swarm` helpers they spawned** (`kill` does not cascade to
   helpers). Never kill `monitor` or `narrator` unless asked.
4. Deliver the unified answer to the user (use an artifact for extensive
   reports) highlighting the recommendation, major cross-check catches, and any
   open decisions.
