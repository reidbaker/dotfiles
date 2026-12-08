---
trigger: always_on
---

# Secret & Credential Hygiene

The goal is to keep secrets out of anything that is stored or shared: chat transcripts, command output, logs, files, commits and PR text.

- Never print a token or key. Don't run `gh auth token` or `gh auth status --show-token` in a shell command, and don't print secret fields from `hosts.yml`, `mcp_config.json` or environment variables.
- Never pass a raw personal access token or API key inline in a `run_command` string.
- Check authentication with `gh auth status` (without `--show-token`), and check file permissions with `ls -l`, never `cat`.
- Exception: only `~/devconfig/bin/gh_as` (invoked by `gh_read_as` and `gh_write_as`) may run `gh auth token --user <login>`. It passes the token only via `GH_TOKEN` to its child `gh` process and never prints, logs, or writes it.
