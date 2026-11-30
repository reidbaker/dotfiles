import 'dart:io';

import 'package:dotfiles/src/agent_doc_sizes/agent_doc_sizes.dart';
import 'package:file/local.dart';

/// Fails when always-loaded agent instructions or a first-party `SKILL.md`
/// grow past their character caps.
///
/// Run from the repository root (the pre-commit hook does). Exit 0 when every
/// file is within its cap, 1 when any cap is exceeded.
void main() {
  const fs = LocalFileSystem();
  final report = measureAgentDocs(fs, fs.currentDirectory.path);
  if (report.ok) {
    stdout.writeln(
      'Agent doc sizes OK: always-loaded ${report.alwaysLoadedChars}/'
      '$kDefaultAlwaysLoadedCap chars across '
      '${report.alwaysLoadedFiles.length} files.',
    );
    return;
  }
  stderr.writeln('ERROR: agent instructions are over their size caps:');
  for (final v in report.violations) {
    stderr.writeln('  $v');
  }
  stderr.writeln(
    'Consolidate overlapping text, or move procedures into a skill or its '
    'references/ folder.',
  );
  exitCode = 1;
}
