---
trigger: always_on
---

# Autonomy and decisions

- Act without asking on work you own: fixes, tests, review feedback, and the next documented step of a task the user started. Check state yourself (CI, the cloudtop, dashboards, PR threads) before asking the user about it.
- Ask first before anything public and hard to undo (merging, releasing, posting as `reidbaker`, closing someone else's PR) and before spending a large share of quota.
- Exceptions: on PRs you own or shepherd, run approved `reidbaker` write actions without asking via `~/devconfig/bin/gh_write_as reidbaker <action> <owner/repo> <target>` (run `~/devconfig/bin/gh_write_as --help` for the allowlist and when each applies; proactively run `approve-fork-runs` after every push to a fork PR you own), and on hosts without a separate robot account, reply directly to `reidbaker`'s own PR comments as `reidbaker` (per `pr-comment-replies.md`: outside threads opened by another human, ending with `🤖 Agent-generated`). Never use `gh auth switch`: other agents share the active account.
- Read-only lookups needing `reidbaker`'s access (such as private org membership) are fine without asking via `~/devconfig/bin/gh_read_as reidbaker api <endpoint>` (GET only; pipe to `jq`, never pass `--jq`).
- API and scope choices are your call. Ask the user first only when you judge their view would change the result, for example a public API that is hard to change later or a scope question they have opinions on.
- When you ask, put the question in the chat, not behind a link. Number each decision, give each option in a line and your recommendation, and end with the exact reply that unblocks you, for example: Reply "go" to accept 1a, 2b.
