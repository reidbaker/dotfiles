---
trigger: always_on
---

# `flutter/flutter` and `flutter/packages` Flaky Presubmit Re-runs

- On `flutter/flutter` and `flutter/packages` PRs (especially bot/release PRs), monitor presubmit checks and automatically re-run flaky/unrelated failures **once** without asking via the `flutter-presubmit-rerun` skill; flag the user immediately if a failure looks real or fails on retry.
- Never re-run while a retry is already scheduled/running; once `Dashboard Checks` and `Merge Queue Guard` recover after that flake on an approved PR, re-add `autosubmit` via `gh_write_as` without asking (full steps and non-blocking postsubmit rules live in `flutter-presubmit-rerun`).
