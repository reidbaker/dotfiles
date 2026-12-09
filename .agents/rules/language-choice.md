---
trigger: always_on
---

# Language choice (default to Dart)

- **Default to Dart** for new scripts, CLIs, linters, validators, tests, and CI helpers whenever the repository uses Dart or has no established scripting language. Prefer zero-dependency `dart:` stdlib (`dart run`) or an in-tree `./bin/dart` over switching to Python for CI runner convenience.
- **Use Python (or another language) when it fits better:**
  1. The repository's existing scripts, tools, or test suite primarily use that language.
  2. A hard tool, runtime, or library constraint requires it (for example, a tool that only executes Python scripts or a required Python-only library).
- **Ad-hoc terminal checks:** Standard Unix CLI tools (`rg`, `jq`, `awk`, `git`) are fine for read-only one-liners; don't commit non-Dart scripts in Dart repos just because `python3` is pre-installed.
