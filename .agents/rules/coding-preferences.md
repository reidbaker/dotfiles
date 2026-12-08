---
trigger: model_decision
description: "Use when writing or reviewing code, tests, or documentation in a PR."
---

# Coding preferences

- **Link to constants instead of copying values.** In Markdown docs, link to the canonical code constant when a linkable constant exists instead of copying its numeric value.
- **Handle and test reachable inputs only.** Don't add code or tests for syntactically impossible inputs (for example, `+-7`) unless a real parser or caller path can reach them.
