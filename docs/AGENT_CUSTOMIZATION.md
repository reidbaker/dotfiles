# Gemini / Antigravity Customization & Sync Guide

This document outlines how the Gemini Agent runtime (Antigravity) discovers agents, skills, and personas, the root causes for missing or stalled customizations, and how to configure `AgentSyncer` in `dotfiles`.

---

## 1. Customization Discovery

The agent runtime searches for customizations across specific locations depending on the environment:

### Global (Machine-Local) Discovery
* **Customization Root**: `~/.gemini/config/` (Note: older versions used `~/.gemini/skills`, but recent versions migrated all global configurations to `~/.gemini/config/`).
* **Declarative Agents (YAML)**:
  * Scans subdirectories in `~/.gemini/config/agents/<agent_name>/` containing `agent.json` (manifest) and `config.yaml` (spec).
  * Scans external directories registered in `~/.gemini/config/agents.json`.
* **Skills**:
  * Scans subdirectories in `~/.gemini/config/skills/<skill_name>/` (containing `SKILL.md`).
  * Scans external directories registered in `~/.gemini/config/skills.json`.
* **Plugins**:
  * Scans subdirectories in `~/.gemini/config/plugins/<plugin_name>/` (containing `plugin.json`).

### Workspace / Repository Discovery
* **Git Repositories**: Scans `.agents/` or `_agents/` at repository root or walks up the directory hierarchy.

---

## 2. Declarative Agent Format (agent.json + config.yaml)

Declarative agents use a structured directory layout:
```text
.agents/agents/<agent_name>/
├── agent.json        # Manifest (AgentScriptItem proto)
└── config.yaml       # Configuration (CustomAgentSpec proto)
```

### Manifest (`agent.json`)
`agent.json` defines agent metadata and UI visibility. `mainAgent: true` belongs here:
```json
{
  "name": "reidbaker-agent",
  "description": "An agent configured with the 'Expert' persona for maximum rigor and candor.",
  "mainAgent": true,
  "configPath": {
    "relativePathToConfig": "config.yaml"
  }
}
```

### Configuration (`config.yaml`)
`config.yaml` maps directly to `CustomAgentSpec`. Do NOT include `mainAgent: true` here, as `CustomAgentSpec` does not define this field and strict YAML-to-proto parsing will fail:
```yaml
coding_agent:
  google_mode: true
  agentic_mode: true
command_execution_policy: auto

prompt_section_customization:
  append_prompt_sections:
    - title: "Expert Communication Guidelines"
      content: |
        You are a world class expert in all domains...
```

---

## 3. Critical Configuration Requirements & Root Causes

1. **Target Directory Layout (`~/.agents` vs `~/.gemini/config`)**:
   * `sync_agents.dart` links skills into `~/.agents/skills/` (and relative workspace links into `<dotfilesDir>/.gemini/skills/`), creates the `~/.gemini/config/skills -> ~/.agents/skills` symlink when absent, links rules into `~/.gemini/config/rules/`, and links agent personas into `~/.agents/agents/`.
   * While `~/.agents/` is a standard cross-runtime directory for tools like Claude/Codex, the Gemini runtime scans `~/.gemini/config/` by default; `~/.gemini/config/skills` bridges skills automatically, while personas in `~/.agents/agents/` are not yet linked into `~/.gemini/config/agents/`.

2. **Placement of `mainAgent: true`**:
   * `mainAgent: true` is a field on the `AgentScriptItem` manifest (`agent.json` or frontmatter for `.md` agents).
   * It tells the UI to include the agent in the main chat persona dropdown.
   * It MUST NOT be placed inside `config.yaml` (which maps to `CustomAgentSpec`).

3. **`google_mode` Setting**:
   * When running in Google environments, `coding_agent.google_mode: true` ensures backend authentication routing and internal tools operate properly.

4. **Section Title Collision**:
   * Do not append sections with the title `"identity"`, as `<identity>` is an internal built-in prompt section. Use a distinct title like `"Expert Communication Guidelines"`.

---

## 4. Current `AgentSyncer` Behavior (`lib/agent_syncer.dart`)

Running `dart run bin/sync_agents.dart` currently manages these targets:

1. **Skills**:
   * Links enabled custom, external, and third-party skills into `~/.agents/skills/<name>` and `<dotfilesDir>/.gemini/skills/<name>`.
   * Ensures `~/.gemini/config/skills` symlinks to `~/.agents/skills` when missing.
2. **Rules**:
   * Links machine-enabled `.agents/rules/*.md` files into `~/.gemini/config/rules/<name>`, backs up conflicting regular files to `.bak`, and prunes dangling symlinks for deleted rules.
3. **Agent Personas**:
   * Links `.agents/agents/<name>` into `~/.agents/agents/<name>` only. Linking personas into `~/.gemini/config/agents/<name>` (or registering `~/.gemini/config/agents.json`) remains an optional future follow-up if needed.
