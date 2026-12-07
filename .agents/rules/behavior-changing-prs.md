---
trigger: model_decision
description: "Use when writing or reviewing PRs that drop or change user-relied behavior, accept regressions, or migrate legacy build or API paths."
---

# Behavior-changing PRs and migrations

Background: flutter/flutter#193693 merged a known regression (split APKs shared a versionCode when it was set only in the manifest); the description called it a warning, not a break.

- **Disclose every trade-off at the top.** If a PR knowingly drops or changes behavior that users relied on, post a top-level PR comment (or a PR-description section) titled "Breaks for users". For each case, say who is affected, what they see (wrong artifact, build failure, or warning), and the workaround. A thread reply or a KDoc note is not enough.
- **Pin each trade-off with a test.** Every documented "not supported" or "not offset" case gets a test that asserts the actual output, not just that a warning was logged. If the output is a wrong artifact that Play or users would reject, it should fail the build by default, not log a warning.
- **Parity table for migrations.** Before you call a migration PR ready, list every input the legacy path honored (for example DSL, product flavor, build type, manifest, placeholders, and user `onVariants` callbacks). Put them in a before/after table in the PR. Each row needs an integration test or an explicit "Breaks for users" entry.
- **Propose an alternative before you accept a regression.** If a reviewer's constraint (for example "no legacy API reads") would cause a regression, first look for a way that respects the constraint and keeps the old behavior, such as a lazy provider evaluated at execution time. Present it, or explain why it can't work, and get explicit sign-off on the regression.
