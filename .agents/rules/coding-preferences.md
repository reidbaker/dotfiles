---
trigger: model_decision
description: "Use when writing or reviewing code, tests, or documentation in a PR."
---

# Coding preferences

- **Link to constants instead of copying values.** In Markdown docs, link to the canonical code constant when a linkable constant exists instead of copying its numeric value.
- **Handle and test reachable inputs only.** Don't add code or tests for syntactically impossible inputs (for example, `+-7`) unless a real parser or caller path can reach them.
- **No speculative defensive edits.** Don't modify working implementation code without a reproduced failure, failing test, or violated contract.
- **Never game metrics by weakening tests.** Never delete, skip, or weaken tests to improve a code-size, complexity, or coverage metric in an automated loop.
