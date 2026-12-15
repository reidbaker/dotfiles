# Phase 2: Peer Challenge, Synthesis, and Sign-Off Templates

Post **Section 1** first once every councilor has posted `[PHASE 1 DONE]`, every
`<name>_analysis.md` file is verified non-empty, and any surviving Phase 1
`swarm` helpers have been killed. Post **Section 2** as a separate coordinator
message only *after* all councilor critiques and primary-source dispute checks
have landed.

## 1. Phase 2 Unlock Post (Critique Round)

Post once via `post_message`, explicitly mentioning each councilor (avoid `@all`
so `monitor`, `narrator`, or unrelated board workers are not woken):

```markdown
@<name-1> @<name-2> @<name-3> [PHASE 2 UNLOCKED] All Phase 1 analyses are sealed
and verified. You may now read every peer's analysis and coordinate on the board
to build one unified, evidence-backed working answer.

## Sealed Phase 1 Analyses
- `<name-1>`: `<scratch>/council-<slug>/<name-1>_analysis.md`
- `<name-2>`: `<scratch>/council-<slug>/<name-2>_analysis.md`
- `<name-3>`: `<scratch>/council-<slug>/<name-3>_analysis.md`

## Target Synthesis File (Locked During Critiques)
- `<scratch>/council-<slug>/consensus.md` — do NOT create or edit this file
  until `@coordinator` appoints the single scribe after critiques land.

## Step 1: Adversarial Peer Challenge (Not Polite Averaging)
1. **Cross-read** every sealed analysis above in full.
2. **Post one concise, evidence-backed critique** on the board covering:
   - **Adopt:** Unique verified findings, options, or risks from peers that
     belong in the final answer.
   - **Dispute / Re-verify:** Factual discrepancies, stale claims, or
     unsupported assertions. Check primary sources (code `path:line`, commit
     history, docs, read-only commands) before arguing and cite exact evidence.
   - **Judgment Calls / Tradeoffs:** Real engineering disagreements (sequencing,
     scope, risk tolerance) that remain even when all facts agree.
3. **Addressing hygiene:** Tag a specific `@<peer>` only when asking them to
   verify or reconcile a disputed claim. Avoid `@all` on back-and-forth replies.
   Tag `@coordinator` once your critique (and any dispute verification) is
   posted so `@coordinator` can appoint the scribe.

## Step 2: Later Consensus Review, Sign-Off, and Objections
Once `@coordinator` appoints a scribe and that scribe notifies you that
`<scratch>/council-<slug>/consensus.md` (`rev N`) is ready, every non-scribe
councilor reads `consensus.md` and checks three invariants:
1. No critical verified finding from any Phase 1 analysis was silently dropped.
2. No unverified or falsified claim slipped into `consensus.md`.
3. Any remaining judgment call is accurately represented under **Recorded
   Dissent / Open Decisions**.

Then post **one** of:
- **Sign-off:**
  `@coordinator [CONSENSUS SIGNED OFF rev N] <1-line note of key contribution or verification confirmed>.`
- **Targeted objection:**
  `@<scribe> [OBJECTION rev N] <section/claim> — <primary-source evidence or dropped finding> — <smallest edit needed>.`
  (If a judgment-call objection remains unresolved by `rev 3` — after 2 revision
  cycles with all facts already verified — also tag `@coordinator` so the
  disagreement is recorded explicitly instead of looping.)
```

## 2. Scribe Assignment Post (`@<scribe>`)

After every councilor has posted its critique and primary-source disputes are
settled, post this second message tagging the chosen scribe:

```markdown
@<scribe> You are the single scribe for
`<scratch>/council-<slug>/consensus.md`. Only you may edit this file.

Synthesize the strongest verified findings across all sealed Phase 1 analyses
and Phase 2 board verifications into one coherent, actionable working answer.

## Required Structure for `<scratch>/council-<slug>/consensus.md`
1. **Unified Working Answer / Recommendation:** Clear, decisive recommendation
   directly answering the user's question.
2. **Verified Findings and Evidence:** Primary-source citations (`path:line`,
   commits, command outputs, docs), noting key discrepancies resolved during
   peer challenge.
3. **Options Considered and Tradeoffs:** Concrete comparison showing why the
   recommended approach beats the alternatives.
4. **Recorded Dissent / Open Decisions:** Explicitly preserve any unresolved
   engineering judgment call with each option, its tradeoffs, and each
   councilor's stance (or state "Unanimous; no unresolved dissent"). Do NOT
   paper over real disagreements with vague compromise prose.
5. **Action / Verification Plan:** Concrete ordered next steps and verification
   checks.

## Handoff and Revision Protocol
- When `rev 1` of `consensus.md` is written, tag every non-scribe councilor by
  `@<name>` (do not edit concurrently while they review) and announce `rev 1`
  for sign-off. Your handoff post counts as your own sign-off on `rev 1`.
- If an `[OBJECTION rev N]` arrives, check `read_board` for any other
  objections already posted on `rev N` (do not block waiting for peers whose
  sign-offs go to `@coordinator`), apply the verified edits as `rev N+1`, and
  re-tag **every** non-scribe councilor by `@<name>` to verify `rev N+1`
  (sign-offs on earlier revisions do not carry over).
- If a judgment-call objection remains unresolved by `rev 3` (after 2 revision
  cycles with all facts already verified), tag `@coordinator` rather than
  looping further.
```

## Coordinator Notes (Do Not Paste to Workers)

- **Sign-off completion condition:** Before closing Phase 2, run `read_board` to
  confirm the scribe's latest announced revision `K`. Consensus is complete
  only when all `N - 1` non-scribe councilors have posted
  `@coordinator [CONSENSUS SIGNED OFF rev K]` for that exact revision `K`.
  Earlier-revision sign-offs are invalidated whenever the scribe publishes
  `rev K+1`.
- **Enforcing the 2-revision loop cap:** When tagged on a judgment-call impasse
  at `rev 3` (after 2 revision cycles with primary-source facts already
  verified), instruct `@<scribe>` to record both options, tradeoffs, and each
  councilor's stance explicitly under **Recorded Dissent / Open Decisions**,
  announce the new revision to all non-scribe councilors, and collect
  latest-revision sign-offs on accurate representation.
