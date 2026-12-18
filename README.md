# Dotfiles & Agent Tooling

Personal dotfiles, development environment configuration, and AI agent skills maintained by Reid Baker.

This repository synchronizes developer shell configurations, editor settings, git tools, and AI agent skills across machines.

---

## 🤖 Agent Infrastructure & Skills

This repository serves as the single source of truth for agent configurations and skills across development machines.

### Conceptual Layout

* **Personally Owned & Maintained Skills (`.agents/skills/`)**:
  * Encode personal workflow standards, high-rigor engineering practices, and platform-specific tooling rules authored and maintained directly in this repository.

* **Curated Third-Party Skills (`third_party/`)**:
  * Skills created and maintained in external upstream repositories that provide useful tooling and framework capabilities.
  * Organized by contributing repository (e.g. `superpowers`, `dash_skills`), with each vendor directory tracking its upstream source, license, and skills snapshot.

* **Externally-Maintained Public Skills (`.agents/skills/skills_config.json` `"external"`)**:
  * Public upstream skills referenced by local path with optional `git_url` and `clone_dir` fields so `sync_agents.dart` auto-clones missing checkouts without modifying existing ones.

* **Private / Non-Public Skills (`~/.gemini/config/external_skills/skills_config.json`)**:
  * Kept strictly outside this public repository in a private manifest symlinked to `~/.gemini/config/external_skills/skills_config.json` on each machine. See [`docs/AGENT_CUSTOMIZATION.md`](docs/AGENT_CUSTOMIZATION.md) for the schema and skill category rules.

* **Agent Persona (`.agents/agents/reidbaker-agent/`)**:
  * Reid Baker's primary agent configuration.

### Validation & CI Enforcement

Skills are statically analyzed using the [`skills_lint`](https://pub.dev/packages/skills_lint) Dart package according to [`skills_lint.yaml`](skills_lint.yaml).

Validation and unit tests are automatically enforced on every push and pull request via GitHub Actions:
* **Workflow**: [`.github/workflows/skills_lint.yaml`](.github/workflows/skills_lint.yaml)

To run validation and tests locally:

```bash
dart run skills_lint
dart run bin/check_agent_doc_sizes.dart
dart analyze --fatal-infos
dart analyze --fatal-infos .agents/skills
dart run cognitive_complexity --fail-threshold 15 lib bin test .agents/skills
dart test
```

On a fresh clone, enable the tracked pre-commit hook:

```bash
git config core.hooksPath .githooks
```

---

## 🛠 Machine Setup & Installation

### 1. Synchronize Agent Skills & Personas

Auto-clone any missing externally-maintained public skill repositories and link all enabled custom, external, and third-party skills, rules, and personas into `~/.agents` and `~/.gemini/config` (including any private manifest symlinked at `~/.gemini/config/external_skills/skills_config.json`):

```bash
dart run bin/sync_agents.dart
```

### 2. Shell & Configuration Setup

Symlink dotfiles into your home directory:

```bash
ln -sf ~/devconfig/.zshrc ~/.zshrc
ln -sf ~/devconfig/.zshenv ~/.zshenv
ln -sf ~/devconfig/.gitconfig ~/.gitconfig
ln -sf ~/devconfig/.bash_aliases ~/.bash_aliases
ln -sf ~/devconfig/.vimrc ~/.vimrc
```

### 3. Machine Secrets & Authentication Setup

Secrets and private tokens are excluded from version control and should be configured per machine:

1. **GitHub Authentication**:
   * Authenticate the GitHub CLI:
     ```bash
     gh auth login
     ```
   * Or export a personal access token in `~/.zshrc.local`:
     ```bash
     export GITHUB_PERSONAL_ACCESS_TOKEN="..."
     ```

2. **Gemini API Key**:
   * Export in `~/.zshrc.local`:
     ```bash
     export GEMINI_API_KEY="..."
     ```

3. **SSH Keys**:
   * Ensure SSH keys exist in `~/.ssh/` (`id_ed25519` or `id_rsa`) and are added to GitHub.

### 4. iTerm2 Jetski Tabs (`jtabs`)

`jtabs` saves which Jetski conversation runs in which iTerm2 tab and resumes
them after a reboot. Build it and add the shell hook:

```bash
dart compile exe bin/jetski_tabs.dart -o ~/bin/jtabs
```

```zsh
# In ~/.zshrc, replacing any older jtabs hook.
if [[ -o interactive && "$TERM_PROGRAM" == "iTerm.app" && -x "$HOME/bin/jtabs" ]]; then
  # Once per boot (mkdir is atomic, so only one of the restored tabs wins):
  # resume saved conversations in the tabs iTerm2 restored.
  if [[ -f "$HOME/.config/jetski-tabs.json" ]] && mkdir "/tmp/jtabs-restored-$UID" 2>/dev/null; then
    ( nohup "$HOME/bin/jtabs" restore </dev/null >>"$HOME/.cache/jtabs.log" 2>&1 & )
  fi
  # Keep the manifest current. A second watch exits at once.
  ( nohup "$HOME/bin/jtabs" watch </dev/null >>"$HOME/.cache/jtabs.log" 2>&1 & )
fi
```

* `jtabs restore` resumes each saved conversation in the shell tab that
  iTerm2 restored in the same folder, and opens a new tab only when no idle
  tab in that folder exists. It never types into a tab that runs `jetski`,
  another program, or a shell script. If iTerm2 can't be queried, it stops
  without opening tabs.
* `jtabs watch` snapshots the open tabs every 5 minutes (`--interval` in
  seconds) into `~/.config/jetski-tabs.json`. It writes nothing while no tab
  runs `jetski`. A saved tab that is not running is kept until it has been
  missing from 3 snapshots in a row. Each change first copies the old manifest
  to `jetski-tabs.json.bak`. One loop runs at a time.
* Tabs started with plain `jetskic` (no `--conversation`) are named from
  `~/.gemini/jetski/cli/history.jsonl`: the conversation whose first prompt
  came after that `jetski` started, in the same folder. When two plain
  `jetskic` tabs in one folder could each own a conversation, both are left
  out rather than risk swapping them.
* `jtabs snapshot` saves the tabs that run `jetski` now. Add
  `--history-fallback` to save from running processes or recent history when
  no tab runs `jetski`. `jtabs list` prints the manifest.

### 5. Agent Log Backups (`agent-log-backup`)

Agents keep conversation logs only on the machine that ran them, and some
versions prune old ones. `agent-log-backup` copies every app folder in
`~/.gemini` that has a `conversations` folder into
`~/agent-log-archive/<machine>/`:

* The `brain` folder: transcripts, tool output, and artifacts, without each
  conversation's `scratch` folder.
* A consistent copy of every conversation database and
  `conversation_summaries.db`, made with SQLite's `VACUUM INTO`. It reads the
  live databases without writing to them, and only copies the ones that
  changed since the last run.

It never deletes from the archive, so conversations stay after the agent
prunes them. With `--remote=<host>`, it then pushes this machine's folder to
the same archive on `<host>` and pulls the other machines' folders, so each
machine keeps a full copy. The archive folder is readable only by you. It
holds internal code and command output, so keep it off shared drives and out
of git.

Build it on each machine:

```bash
dart compile exe bin/backup_agent_logs.dart -o ~/bin/agent-log-backup
```

On the Mac, run it at login and every 6 hours with a launch agent. SSH needs
a fresh `gcert`, so a run that can't reach the remote still archives locally
and the next run catches up. Save this as
`~/Library/LaunchAgents/com.reidbaker.agent-log-backup.plist`, replacing
`<home>` and `<cloudtop-host>`, then run
`launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/com.reidbaker.agent-log-backup.plist`:

```xml
<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
  <key>Label</key><string>com.reidbaker.agent-log-backup</string>
  <key>ProgramArguments</key>
  <array>
    <string><home>/bin/agent-log-backup</string>
    <string>--remote=<cloudtop-host></string>
  </array>
  <key>StartInterval</key><integer>21600</integer>
  <key>RunAtLoad</key><true/>
  <key>ProcessType</key><string>Background</string>
  <key>StandardOutPath</key><string><home>/Library/Logs/agent-log-backup.log</string>
  <key>StandardErrorPath</key><string><home>/Library/Logs/agent-log-backup.log</string>
</dict>
</plist>
```

On the Cloudtop, archive locally every 6 hours with cron (`crontab -e`). The
Mac's runs pull this copy:

```
17 */6 * * * $HOME/bin/agent-log-backup >> $HOME/.cache/agent-log-backup.log 2>&1
```
