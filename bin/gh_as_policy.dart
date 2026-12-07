import 'dart:io';

import 'package:dotfiles/src/gh_as/gh_as_policy.dart';
import 'package:dotfiles/src/pr_triage/github_fetcher.dart';

/// Allowlist check behind `bin/gh_as`.
///
/// Prints the `gh` commands to run, one per line with tab-separated
/// arguments: for `read <login> api ...`, the request itself; for
/// `write <login> <action> <owner/repo> <target>`, the commands for the
/// action. A refused request exits [kRejectedExitCode] with the reason on
/// stderr.
Future<void> main(List<String> args) async {
  if (args.length == 1 && args.first == 'write-help') {
    stdout.writeln(writeUsage);
    return;
  }
  try {
    final plan = switch (args.firstOrNull) {
      'read' => [planRead(args.sublist(1))],
      'write' => await planWrite(args.sublist(1), defaultCommandRunner),
      _ => throw GhAsException('usage: gh_as_policy.dart <read|write> ...'),
    };
    if (plan.isEmpty) stderr.writeln('nothing to do');
    for (final command in plan) {
      stdout.writeln(command.join('\t'));
    }
  } on GhAsException catch (e) {
    stderr.writeln(e.message);
    exitCode = e.exitCode;
  }
}
