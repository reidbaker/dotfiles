---
trigger: always_on
---

# Secret & Credential Hygiene

The goal is to keep secrets out of anything that is stored or shared: chat transcripts, command output, logs, files, commits and PR text.

- Never print a token or key. Don't run `gh auth token` or `gh auth status --show-token` in a shell command, and don't print secret fields from `hosts.yml`, `mcp_config.json` or environment variables.
- Never pass a raw personal access token or API key inline in a `run_command` string.
- Check authentication with `gh auth status` (without `--show-token`), and check file permissions with `ls -l`, never `cat`.
- Exception: only `bin/gh_as` in `~/devconfig`, which `bin/gh_read_as` and `bin/gh_write_as` run, reads a token. It runs `gh auth token --user <login>` in its own process and passes the token only as `GH_TOKEN` to its own `gh` child processes. The wrappers exist because `reidbaker-agent` lacks some access that approved tasks need, and `gh auth switch` would change the account for every agent at once. `gh_read_as` allows any read-only `gh api` GET request, for example the org membership that `bin/trust_check.dart` reads and `reidbaker-agent` can't see. `gh_write_as` allows only the `reidbaker` actions listed in `autonomy-and-decisions.md`. The wrappers must never print, log or write the token, and their tests check that.
