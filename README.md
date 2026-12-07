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

* **Agent Persona (`.agents/agents/reidbaker-agent/`)**:
  * Reid Baker's primary agent configuration.

### Validation & CI Enforcement

Skills are statically analyzed using the [`skills_lint`](https://pub.dev/packages/skills_lint) Dart package according to [`skills_lint.yaml`](skills_lint.yaml).

Validation and unit tests are automatically enforced on every push and pull request via GitHub Actions:
* **Workflow**: [`.github/workflows/skills_lint.yaml`](.github/workflows/skills_lint.yaml)

To run validation and tests locally:

```bash
dart run skills_lint
dart test
```

---

## 🛠 Machine Setup & Installation

### 1. Synchronize Agent Skills & Personas

Link all custom and third-party skills and personas into your global `~/.agents` directory (enabling them across all repositories on this machine):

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
# In ~/.zshrc: once per boot, resume saved tabs, then keep the manifest current.
if [[ -o interactive && "$TERM_PROGRAM" == "iTerm.app" && ! -f "/tmp/jtabs-restored-$UID" && -x "$HOME/bin/jtabs" ]]; then
  touch "/tmp/jtabs-restored-$UID"
  [[ -f "$HOME/.config/jetski-tabs.json" ]] && "$HOME/bin/jtabs" restore
  ( nohup "$HOME/bin/jtabs" watch </dev/null >/dev/null 2>&1 & )
fi
```

* `jtabs restore` resumes each saved conversation in the shell tab that
  iTerm2 restored in the same folder, and opens a new tab only when no idle
  tab in that folder exists. It never types into a tab that runs `jetski` or
  another program.
* `jtabs watch` snapshots the open tabs every 5 minutes (`--interval` in
  seconds) into `~/.config/jetski-tabs.json`. It writes only when at least one
  tab runs `jetski` and the content changed, so it never replaces the saved
  tabs with an empty list before `restore` runs. One loop runs at a time; a
  second `watch` exits.
* Tabs started with plain `jetskic` (no `--conversation`) are named from
  `~/.gemini/jetski/cli/history.jsonl`: the first conversation whose first
  prompt came after that `jetski` started, in the same folder.
* `jtabs snapshot` saves the open tabs on demand, and `jtabs list` prints the
  manifest.
