import 'dart:io';

import 'package:dotfiles/src/agent_doc_sizes/agent_doc_sizes.dart';
import 'package:file/local.dart';
import 'package:path/path.dart' as p;

/// Fails when always-loaded agent instructions or a first-party `SKILL.md`
/// grow past their character caps, or an enabled rule lacks valid
/// frontmatter.
///
/// Measures the repository that contains this script, so it works from any
/// directory. Exit 0 when every check passes, 1 otherwise.
void main() {
  const fs = LocalFileSystem();
  final root = p.dirname(p.dirname(p.fromUri(Platform.script)));
  final report = measureAgentDocs(fs, root);
  if (report.ok) {
    stdout.writeln(
      'Agent doc sizes OK: always-loaded ${report.alwaysLoadedChars}/'
      '$kDefaultAlwaysLoadedCap chars across '
      '${report.alwaysLoadedFiles.length} files (largest set: '
      '${report.machine}).',
    );
    return;
  }
  if (report.frontmatterErrors.isNotEmpty) {
    stderr.writeln('ERROR: enabled rules have invalid frontmatter:');
    for (final error in report.frontmatterErrors) {
      stderr.writeln('  $error');
    }
  }
  if (report.violations.isNotEmpty) {
    stderr.writeln('ERROR: agent instructions are over their size caps:');
    for (final v in report.violations) {
      stderr.writeln('  $v');
    }
    stderr.writeln(
      'Consolidate overlapping text, or move procedures into a skill or its '
      'references/ folder.',
    );
  }
  exitCode = 1;
}
