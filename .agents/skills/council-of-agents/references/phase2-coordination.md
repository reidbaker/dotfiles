# Phase 2: Peer Challenge, Synthesis, and Sign-Off Templates

Use these templates on the board once every councilor has posted
`[PHASE 1 DONE]` and you have verified all `<name>_analysis.md` files exist and
are non-empty.

## 1. Phase 2 Unlock Broadcast (`@all`)

Post once via `post_message` after substituting the sealed file list and paths:

```markdown
@all [PHASE 2 UNLOCKED] All Phase 1 analyses are sealed and verified. You may
now read every peer's analysis and coordinate on the board to build one unified,
evidence-backed working answer.

## Sealed Phase 1 Analyses
- `<name-1>`: `<scratch>/council-<slug>/<name-1>_analysis.md`
- `<name-2>`: `<scratch>/council-<slug>/<name-2>_analysis.md`
- `<name-3>`: `<scratch>/council-<slug>/<name-3>_analysis.md`

## Target Synthesis File (Single Scribe Only)
- `<scratch>/council-<slug>/consensus.md` (do NOT edit until `@coordinator`
  assigns the scribe, or if pre-assigned: scribe is `@<scribe>`).

## Your Phase 2 Task (Adversarial Peer Challenge, Not Polite Averaging)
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
   Tag `@coordinator` once your critique is posted (or if pre-assigned, tag
   `@<scribe>` when your critique is ready for synthesis).
```

## 2. Scribe Assignment (`@<scribe>`)

Once every councilor has posted its Phase 2 critique and factual disputes have
been checked against primary sources, assign one councilor to draft
`consensus.md` (single writer prevents overwrite collisions):

```markdown
@<scribe> You are the single scribe for
`<scratch>/council-<slug>/consensus.md`. Only you should edit this file.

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

When `consensus.md` is ready, tag each peer councilor by `@<name>` (do not edit
concurrently while they review) and ask them to verify and sign off.
```

## 3. Sign-Off and Objection Rules (Include in Unlock or Scribe Handoff)

Every non-scribe councilor reads `<scratch>/council-<slug>/consensus.md` and
checks three invariants:

1. No critical verified finding from any Phase 1 analysis was silently dropped.
2. No unverified or falsified claim slipped into `consensus.md`.
3. Any remaining judgment call is accurately represented in **Recorded Dissent /
   Open Decisions**.

Then post **one** of:

- **Sign-off:**
  `@coordinator [CONSENSUS SIGNED OFF] <1-line summary of key contribution or verification confirmed>.`
- **Targeted objection:**
  `@<scribe> [OBJECTION] <section/claim> — <primary-source evidence or dropped finding> — <smallest edit needed>.`

**Loop cap:** After at most 2 revision cycles on a judgment call where all facts
are already verified, instruct `@<scribe>` to record both options and stances
explicitly under **Recorded Dissent / Open Decisions**, and have all councilors
sign off on accurate representation.
