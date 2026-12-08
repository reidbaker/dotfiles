# AGENTS.md

## Stack & Layout
- **Language**: Dart (SDK >= 3.13).
- **Custom Skills**: `.agents/skills/<skill-name>/`
- **Third-Party Skills**: `third_party/<repo>/skills/<skill-name>/` (must include `LICENSE`).
- **Agent Personas**: `.agents/agents/<agent-name>/`

## Commands & Workflow
- **Lint Skills**: `dart run skills_lint`
- **Check Doc Sizes**: `dart run bin/check_agent_doc_sizes.dart` (`AGENTS.md` + enabled `always_on` rules per machine <= 15k chars; valid rule frontmatter; each `SKILL.md` <= 25k)
- **Static Analysis**: `dart analyze --fatal-infos` and `dart analyze --fatal-infos .agents/skills`
- **Check Complexity**: `dart run cognitive_complexity --fail-threshold 15 lib bin test .agents/skills`
- **Run Tests**: `dart test`
- **Sync System**: `dart run bin/sync_agents.dart`

## Hard Rules
- Write all skill CLIs, helpers, and scripts in Dart (never Python or bash). Exceptions are rare and require a hard tool constraint where Dart cannot execute (for example, Jetski's `run_workflow` tool, which only runs Python orchestration scripts, or macOS `osascript` AppleScript bridges).
- All Dart code must pass `dart analyze --fatal-infos` with zero issues.
- All Dart code must maintain cognitive complexity <= 15 per declaration.
- Keep static context dense and minimal; procedural task knowledge belongs in dynamic skills (`SKILL.md`).
- Commit messages must concisely state what changed and why.
