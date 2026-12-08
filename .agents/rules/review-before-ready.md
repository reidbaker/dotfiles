---
trigger: always_on
---

# Code review before ready

- Before you tell the user that the first draft of a PR is ready for their review, run one `adversarial-review` pass on it without asking, fix or report what it finds, and re-run `adversarial-review` scoped to the fix diff (`git diff <reviewed-sha>..<head>`). Run `persona-review` on implementation PRs only when the user explicitly asks for it.
- Taking a PR out of draft asks a coworker for their time, so respect it. Ask only for what we can't do ourselves: the change is as close to landing as we can make it, or the PR description says exactly what feedback we want from them. Don't leave them problems we could have found first. Green CI, a READY verdict from `pr_triage.dart` and room under a PR cap don't show this. `reidbaker` approving the PR is one signal that it's ready.
- For later edits outside that fix diff, decide yourself whether another review pass is needed, based on size and risk.
- Log every applied review pass, user-requested undo/rework of a review finding, and ready call as one JSON line in `~/.agents/review-log.jsonl` (create it if missing; see the `review-value-audit` skill for the exact schema). Never put secrets or internal hostnames in the log.
