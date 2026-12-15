---
name: council-of-agents
description: >-
  Runs a multi-agent council over the swarm board where several agents (often
  distinct models on high or extra-high effort) investigate a hard problem
  completely independently first, seal their conclusions without peeking at
  peers, and then coordinate on the board to challenge claims and synthesize
  one unified working answer. Use ONLY when the user explicitly asks for a
  council of agents or independent multi-model analysis and consensus.
  Expensive; don't use for routine tasks, single-owner implementations, or PR
  reviews (use adversarial-review or persona-review instead).
---

# Council of Agents

Runs an independent multi-agent council that prevents groupthink and early
anchoring before synthesizing one evidence-backed working answer.

## Cost and scope guard

A council spawns multiple high-effort agents (plus any research helpers they
create) and runs a second cross-reading, challenge, and synthesis round. **Only
run a council when the user explicitly asks for one.**

- **Use for:** Open-ended root-cause investigations, messy long-lived issues,
  architecture tradeoffs, or strategy calls where independent exploration and
  adversarial cross-checking pay off.
- **Do NOT use for:** Routine coding, single-PR bug hunting
  ([`adversarial-review`](../adversarial-review/SKILL.md)), clean-room PR
  rewrites ([`complete-do-over`](../complete-do-over/SKILL.md)), or
  parallelizable implementation splits where workers own disjoint files (use the
  `swarm` skill directly).

## Workflow overview

| Phase | Owner | Board visibility | Template | Output |
|---|---|---|---|---|
| 1. Sealed Investigation | All councilors in parallel (+ private helpers) | Seal-only (`[PHASE 1 DONE]`, zero findings on board) | [references/phase1-brief.md](references/phase1-brief.md) | `<scratch>/council-<slug>/<name>_analysis.md` |
| Gate | Coordinator | Silent verification (nudge or recover stalls only) | — | All sealed files verified present and non-empty |
| 2. Challenge & Synthesis | All councilors -> single scribe -> all sign off | Full peer debate, verification, and sign-off | [references/phase2-coordination.md](references/phase2-coordination.md) | `<scratch>/council-<slug>/consensus.md` + sign-offs |
| Finish | Coordinator | `[done] <summary>` (no `@` mentions) | — | Councilors + leftover helpers killed; unified answer delivered |

## Prerequisites: models, quota, and board setup

1. **Read the `swarm` skill** before calling `swarm` tools if you have not
   loaded it in this session.
2. **Discover available models and check quota:** Call
   `swarm{action:"models", all:true}`.
   - Match each model family and effort level the user requested. If a requested
     family's highest tier uses a different suffix (for example, `max` when the
     user asked for "extra high" and no `xhigh` tier exists for that family),
     map to the closest highest tier and state the mapping explicitly to the
     user.
   - **Never substitute models on your own initiative.** If the user asks for a
     council without naming models or effort levels, ask which models and effort
     tiers they want before spawning. (If the user asks for multiple independent
     councilors on the current model, leave `model` omitted.)
   - Check `quota_remaining` (and `quota_note` if AI credits cover it) for every
     selected model. Warn the user before spawning if any requested model is
     exhausted or critically low.
3. **Check existing board state:** Call `swarm{action:"status"}`.
   - Name the swarm with `swarm{action:"title", title:"<Topic> Council"}`.
   - Follow the `swarm` skill's `monitor` and `narrator` rules (add them only if
     `swarm_monitor` / `swarm_narrator` are in your skill list; if a `monitor`
     already exists from earlier in the session, do not add a duplicate — post
     `@<monitor-name> resume` if a restart stopped it).
4. **Create an external scratch directory:** `<scratch>/council-<slug>/`
   (outside any repository under investigation, so untracked scratch files never
   dirty a checkout). Reserve `<name>_analysis.md` and `<name>_work/` per
   councilor plus `consensus.md` for Phase 2.
5. **Pin the shared starting context:** Identify the exact question, issue/PR or
   doc references, target repositories, and read-only baseline ref (such as
   `origin/main`, `origin/master`, or a pinned commit SHA) so every councilor
   investigates the same ground truth.

## Phase 1: Sealed Independent Investigation (Anti-Anchoring)

The core failure mode of multi-agent boards is **early anchoring**: if the first
finisher — or one of its helpers — posts findings to the shared board, slower
peers read them and converge instead of exploring independently.

Enforce a strict seal:

1. **Spawn all councilors in parallel in one turn** (`swarm{action:"add"}`),
   using short, lowercase roster names (`<councilor-a>`, `<councilor-b>`, etc.)
   and pinning each to its requested `model`. Use `workspace:"inherit"` for
   read-only investigations; use `workspace:"share"` only if councilors must
   edit files or run conflicting builds concurrently.
2. **Brief every councilor identically.** Paste the full substituted text of
   [references/phase1-brief.md](references/phase1-brief.md) directly into each
   `brief` (do not send only the file path — fresh workers may not have access
   to this skill directory, and every `add` brief is posted publicly on the
   board, so identical framing prevents asymmetric hints). Substitute:
   - the councilor's roster name and assigned model,
   - the exact question, sources, and baseline ref,
   - its private output file (`<scratch>/council-<slug>/<name>_analysis.md`) and
     private helper work directory (`<scratch>/council-<slug>/<name>_work/`),
   - explicit read-only / non-destructive guardrails (inspect the baseline via
     `git show` or read-only APIs; never edit the user's working tree or post
     externally unless explicitly asked).
3. **Keep Phase 1 helpers off the shared board.** Councilors may spin up
   autonomous helpers to parallelize research, but helpers must not break the
   seal:
   - **Use private `invoke_subagent` when available** instead of
     `swarm{action:"add"}`. Private subagents stay completely off the shared
     board, so neither delegation prompts nor helper outputs can leak to peer
     councilors.
   - **If a councilor spawns helpers via `swarm{action:"add"}`:**
     - Keep the helper's `add` brief strictly neutral (target files or factual
       lookups only — zero hypotheses or preliminary conclusions, because `add`
       briefs are public on the board).
     - The helper must write findings **only** to files inside the councilor's
       private scratch subdirectory (`<scratch>/council-<slug>/<name>_work/`).
     - The helper must post **only a 1-line seal with zero findings or
       summaries** on the shared board (for example:
       `@<councilor> [HELPER DONE] Sealed <filename>; no findings on board.`).
     - Helpers inherit the same no-peeking rule (never read peer files).
4. **Enforce the councilor seal.** Each councilor writes its complete,
   evidence-backed analysis to `<scratch>/council-<slug>/<name>_analysis.md` and
   posts **only a 1-line seal** on the board:
   `@coordinator [PHASE 1 DONE] Sealed <name>_analysis.md; waiting for Phase 2.`
   Zero findings, citations, or conclusions go on the board until Phase 2 opens.
5. **Show the user the live board** on the launch turn (as instructed by the
   `swarm` skill) and end the turn. Remember that `post_message`, `read_board`,
   and `swarm_wait` appear one turn after the first `swarm add`.

## Coordinator Gate (Between Phase 1 and Phase 2)

Do not unlock Phase 2 until **every** councilor has posted `[PHASE 1 DONE]`
(unless the user explicitly approves proceeding without an unavailable member).

- **Verify files on disk:** Confirm every `<name>_analysis.md` exists and is
  non-empty before unlocking Phase 2.
- **Do not amplify accidental leaks:** If a councilor or helper leaks findings
  on the board early, avoid repeating or summarizing them; note any meaningful
  contamination when reporting the final outcome.
- **Handle stalls or quota exhaustion cleanly:**
  - Nudge a stalled member by `@<name>` without mentioning peer findings.
  - If a councilor hits quota exhaustion (`swarm{action:"status"}` still shows
    `waiting`), check `swarm{action:"models", all:true}` and inform the user
    before switching its model or dropping a seat — never silently substitute a
    model the user did not choose.

## Phase 2: Peer Challenge, Verification, and Synthesis

Once every Phase 1 file is verified sealed, unlock Phase 2 with one `@all` post
containing the full substituted text of
[references/phase2-coordination.md](references/phase2-coordination.md) (listing
every sealed `<name>_analysis.md` path and the target
`<scratch>/council-<slug>/consensus.md` path):

1. **Cross-read:** Every councilor reads all sealed `<name>_analysis.md` files.
2. **Adversarial peer challenge (not polite averaging):** On the board, each
   councilor posts a concise, primary-source critique identifying:
   - unique verified findings, options, or risks from peers to adopt,
   - factual discrepancies or questionable claims re-verified directly against
     primary sources (code `path:line`, commit history, upstream docs, read-only
     command outputs),
   - real engineering disagreements (tradeoffs, sequencing, risk tolerance).
3. **Single-scribe consensus draft:** Assign **one** councilor as scribe (either
   in the unlock post or after Round 2 critiques land, choosing the member with
   the clearest verified structure) to write
   `<scratch>/council-<slug>/consensus.md`. Only the scribe edits `consensus.md`
   so concurrent writes never collide.
4. **Explicit sign-off (or recorded dissent):** Every other councilor reads
   `consensus.md`, checks that no critical verified finding was dropped and no
   unverified claim slipped in, and posts either:
   - `@coordinator [CONSENSUS SIGNED OFF]` (with a 1-line note of what it
     contributed or confirmed), or
   - a targeted objection to `@<scribe>` naming the exact section and
     primary-source evidence needed to resolve it.
   If a genuine engineering judgment call remains unresolved after facts are
   verified (cap at 2 revision cycles), have the scribe record both options,
   tradeoffs, and stances explicitly in `consensus.md` rather than papering over
   the disagreement, then sign off on accurate representation.

## Finish & Cleanup

1. **Verify sign-off and read `consensus.md` yourself** to confirm every
   councilor signed off and the final synthesis is coherent and evidence-backed.
2. **Quiet the monitor:** Post `[done] <short summary>` on the board with **no
   `@` mentions**.
3. **Kill temporary workers and leftover helpers:** Check `swarm{action:"status"}`
   and kill every councilor **plus any helper workers they spawned via
   `swarm{action:"add"}`** that are still alive (`kill` on a councilor does not
   kill its helpers). Never kill `monitor` or `narrator` unless the user asks.
4. **Deliver the unified answer cleanly to the user:** Present extensive reports
   as an artifact (or point to `consensus.md` and the sealed analyses) with a
   crisp summary in chat highlighting the recommendation, major cross-check
   catches, and any recorded tradeoffs needing the user's call.

## Anti-patterns

- **Early board leaks** — posting Phase 1 hypotheses, summaries, or helper
  findings before all seals land, anchoring slower peers.
- **Chatty `swarm` helpers in Phase 1** — spawning `swarm{action:"add"}` helpers
  that post findings (or carry hypotheses in public `add` briefs) instead of
  using private `invoke_subagent` or strict 1-line zero-finding seals.
- **Silent model substitution** — swapping a user-requested model without
  telling the user.
- **Polite averaging** — blending conflicting claims into vague compromise
  instead of verifying facts against primary sources and recording real
  tradeoffs.
- **Multi-writer synthesis** — letting multiple councilors edit `consensus.md`
  concurrently instead of assigning one scribe.
- **Orphaned helpers** — killing councilors without checking
  `swarm{action:"status"}` for leftover helpers they spawned.
- **Unrequested councils** — paying multi-model council cost on routine tasks or
  single-PR reviews where [`adversarial-review`](../adversarial-review/SKILL.md)
  or a single agent fits better.
