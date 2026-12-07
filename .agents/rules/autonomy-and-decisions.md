---
trigger: always_on
---

# Autonomy and decisions

- Act without asking on work you own: fixes, tests, review feedback, and the next documented step of a task the user started. Check state yourself (CI, the cloudtop, dashboards, PR threads) before asking the user about it.
- Ask first before anything public and hard to undo (merging, releasing, posting as `reidbaker`, closing someone else's PR) and before spending a large share of quota.
- Exceptions: on PRs you own or shepherd, do these as `reidbaker` without asking, with `~/devconfig/bin/gh_write_as reidbaker <action> <owner/repo> <target>`. Never use `gh auth switch`: other agents share the active account.
  - add the `CICD` label: `add-cicd-label <owner/repo> <pr>`.
  - add `cp: stable` or `cp: beta` to a merged PR when starting a cherry-pick the user asked for, and `cp: review` to the cherry-pick PR: `add-cp-stable-label`, `add-cp-beta-label`, `add-cp-review-label <owner/repo> <pr>`.
  - approve fork GitHub Actions runs: `approve-fork-runs <owner/repo> <head-sha>` (run proactively after every push to a fork PR you own, including `flutter/flutter`, `flutter/website`, and `flutter/cocoon`, so the user does not have to click "Approve workflows").
  - re-add `autosubmit`: `add-autosubmit-label <owner/repo> <pr>`.
  - comment `/gcbrun` to start Cloud Build checks that wait on a collaborator: `comment-gcbrun <owner/repo> <pr>`.
  - add `reidbaker` as a reviewer when asked by the user: `add-self-reviewer <owner/repo> <pr>`.
- Any read-only lookup that needs `reidbaker`'s access, such as private org membership, is fine without asking. Use `~/devconfig/bin/gh_read_as reidbaker api <endpoint>`. It allows only GET requests, and it refuses `--jq` because gh's jq can read the token from the environment. Pipe its output to `jq` instead.
- API and scope choices are your call. Ask the user first only when you judge their view would change the result, for example a public API that is hard to change later or a scope question they have opinions on.
- When you ask, put the question in the chat, not behind a link. Number each decision, give each option in a line and your recommendation, and end with the exact reply that unblocks you, for example: Reply "go" to accept 1a, 2b.
